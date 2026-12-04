{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Fleet.Driver
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.Driver
import qualified API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Dashboard.Common.Driver
import qualified Dashboard.ProviderPlatform.Management.DriverRegistration
import qualified Data.Time
import qualified Domain.Action.Dashboard.Fleet.Driver
import qualified Domain.Action.DashboardAuth.Fleet.Driver
import qualified Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Alert.AlertRequestType
import qualified Domain.Types.FleetBadgeType
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.External.Maps
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "driver" :> (GetDriverFleetAccessList :<|> GetDriverFleetOwnerList :<|> PostDriverFleetAccessSelect :<|> PostDriverFleetV2AccessSelect :<|> PostDriverFleetV2AccessMultiOwnerIdSelect :<|> PostDriverFleetAddVehicles :<|> PostDriverAddRidePayoutAccountNumber :<|> PostDriverFleetAddVehicle :<|> GetDriverFleetGetDriverRequests :<|> PostDriverFleetRespondDriverRequest :<|> PostDriverFleetAddRCWithoutDriver :<|> GetDriverFleetGetAllVehicle :<|> GetDriverFleetGetAllDriver :<|> GetDriverFleetGetAllBadge :<|> PostDriverFleetUnlink :<|> PostDriverFleetRemoveVehicle :<|> PostDriverFleetCashRideUpdate :<|> GetDriverFleetConfig :<|> PostDriverFleetConfigUpdate :<|> GetDriverFleetDriverAutoAssign :<|> PostDriverFleetDriverAutoAssign :<|> PostDriverFleetRemoveDriver :<|> GetDriverFleetTotalEarning :<|> GetDriverFleetVehicleEarning :<|> GetDriverFleetDriverEarning :<|> GetDriverFleetBookings :<|> GetDriverFleetAssignments :<|> GetDriverFleetDriverVehicleAssociation :<|> GetDriverFleetDriverListStats :<|> GetDriverFleetDriverAssociation :<|> GetDriverFleetVehicleAssociation :<|> PostDriverFleetVehicleEdit :<|> PostDriverFleetVehicleDriverRcStatus :<|> PostDriverUpdateFleetOwnerInfo :<|> GetDriverFleetOwnerInfo :<|> GetDriverFleetOperatorInfo :<|> PostDriverFleetSendJoiningOtp :<|> PostDriverFleetVerifyJoiningOtp :<|> GetDriverFleetRoutes :<|> GetDriverFleetPossibleRoutes :<|> PostDriverFleetTripPlanner :<|> GetDriverFleetTripTransactions :<|> PostDriverFleetAddDrivers :<|> PostDriverFleetAddDriverBusRouteMapping :<|> PostDriverFleetLinkRCWithDriver :<|> PostDriverDashboardFleetWmbTripEnd :<|> GetDriverDashboardFleetTripWaypoints :<|> GetDriverFleetWmbRouteDetails :<|> PostDriverFleetGetNearbyDrivers :<|> PostDriverDashboardFleetTrackDriver :<|> GetDriverDashboardInternalHelperGetFleetOwnerId :<|> GetDriverDashboardInternalHelperGetFleetOwnerIds :<|> GetDriverFleetStatus :<|> PostDriverFleetLocationList :<|> PostDriverFleetGetDriverDetails :<|> PostDriverFleetGetNearbyDriversV2 :<|> GetDriverFleetDashboardAnalyticsAllTime :<|> GetDriverFleetDashboardAnalytics :<|> PostDriverFleetDashboardAnalyticsCache :<|> PostDriverDashboardFleetEstimateRoute :<|> PostDriverFleetApproveDriver :<|> PostDriverFleetOnboardingLinkConsent :<|> PostDriverFleetDriverUpdate :<|> PostDriverFleetDriverChangeFleetOwner :<|> PostDriverFleetVehicleChangeFleetOwner :<|> GetDriverFleetDriverDetails :<|> PostDriverFleetTripTransactionsV2 :<|> GetDriverFleetVehicleListStats :<|> GetDriverFleetDriverOnboardedDriversAndUnlinkedVehicles :<|> GetDriverFleetStatusSummary :<|> GetDriverFleetScheduledBookingList :<|> PostDriverFleetScheduledBookingAssign :<|> PostDriverFleetScheduledBookingCancel :<|> PostDriverFleetScheduledBookingReassign :<|> GetDriverVehicleInfo)

type GetDriverFleetAccessList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_ACCESS_LIST"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetAccessList

type GetDriverFleetOwnerList = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_OWNER_LIST" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetOwnerList

type PostDriverFleetAccessSelect =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ACCESS_SELECT"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAccessSelect

type PostDriverFleetV2AccessSelect =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_V2_ACCESS_SELECT"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetV2AccessSelect

type PostDriverFleetV2AccessMultiOwnerIdSelect =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_V2_ACCESS_MULTI_OWNER_ID_SELECT"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetV2AccessMultiOwnerIdSelect

type PostDriverFleetAddVehicles =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_VEHICLES"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAddVehicles

type PostDriverAddRidePayoutAccountNumber =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_ADD_RIDE_PAYOUT_ACCOUNT_NUMBER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverAddRidePayoutAccountNumber

type PostDriverFleetAddVehicle =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_VEHICLE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAddVehicle

type GetDriverFleetGetDriverRequests =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_GET_DRIVER_REQUESTS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetGetDriverRequests

type PostDriverFleetRespondDriverRequest =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_RESPOND_DRIVER_REQUEST"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetRespondDriverRequest

type PostDriverFleetAddRCWithoutDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_RC_WITHOUT_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAddRCWithoutDriver

type GetDriverFleetGetAllVehicle =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_GET_ALL_VEHICLE"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetGetAllVehicle

type GetDriverFleetGetAllDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_GET_ALL_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetGetAllDriver

type GetDriverFleetGetAllBadge =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_GET_ALL_BADGE"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetGetAllBadge

type PostDriverFleetUnlink = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_UNLINK" :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetUnlink

type PostDriverFleetRemoveVehicle =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_REMOVE_VEHICLE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetRemoveVehicle

type PostDriverFleetCashRideUpdate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_CASH_RIDE_UPDATE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetCashRideUpdate

type GetDriverFleetConfig = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_CONFIG" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetConfig

type PostDriverFleetConfigUpdate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_CONFIG_UPDATE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetConfigUpdate

type GetDriverFleetDriverAutoAssign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_AUTO_ASSIGN"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverAutoAssign

type PostDriverFleetDriverAutoAssign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_AUTO_ASSIGN"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetDriverAutoAssign

type PostDriverFleetRemoveDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_REMOVE_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetRemoveDriver

type GetDriverFleetTotalEarning =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_TOTAL_EARNING"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetTotalEarning

type GetDriverFleetVehicleEarning =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_VEHICLE_EARNING"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetVehicleEarning

type GetDriverFleetDriverEarning =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_EARNING"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverEarning

type GetDriverFleetBookings = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_BOOKINGS" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetBookings

type GetDriverFleetAssignments =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_ASSIGNMENTS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetAssignments

type GetDriverFleetDriverVehicleAssociation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_VEHICLE_ASSOCIATION"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverVehicleAssociation

type GetDriverFleetDriverListStats =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_LIST_STATS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverListStats

type GetDriverFleetDriverAssociation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_ASSOCIATION"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverAssociation

type GetDriverFleetVehicleAssociation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_VEHICLE_ASSOCIATION"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetVehicleAssociation

type PostDriverFleetVehicleEdit =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_EDIT"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetVehicleEdit

type PostDriverFleetVehicleDriverRcStatus =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_DRIVER_RC_STATUS"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetVehicleDriverRcStatus

type PostDriverUpdateFleetOwnerInfo =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_UPDATE_FLEET_OWNER_INFO"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverUpdateFleetOwnerInfo

type GetDriverFleetOwnerInfo = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_OWNER_INFO" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetOwnerInfo

type GetDriverFleetOperatorInfo =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_OPERATOR_INFO"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetOperatorInfo

type PostDriverFleetSendJoiningOtp =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SEND_JOINING_OTP"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetSendJoiningOtp

type PostDriverFleetVerifyJoiningOtp =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VERIFY_JOINING_OTP"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetVerifyJoiningOtp

type GetDriverFleetRoutes = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_ROUTES" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetRoutes

type GetDriverFleetPossibleRoutes =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_POSSIBLE_ROUTES"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetPossibleRoutes

type PostDriverFleetTripPlanner =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_TRIP_PLANNER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetTripPlanner

type GetDriverFleetTripTransactions =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_TRIP_TRANSACTIONS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetTripTransactions

type PostDriverFleetAddDrivers =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_DRIVERS"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAddDrivers

type PostDriverFleetAddDriverBusRouteMapping =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_DRIVER_BUS_ROUTE_MAPPING"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetAddDriverBusRouteMapping

type PostDriverFleetLinkRCWithDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_LINK_RC_WITH_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetLinkRCWithDriver

type PostDriverDashboardFleetWmbTripEnd =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_WMB_TRIP_END"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverDashboardFleetWmbTripEnd

type GetDriverDashboardFleetTripWaypoints =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_DASHBOARD_FLEET_TRIP_WAYPOINTS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverDashboardFleetTripWaypoints

type GetDriverFleetWmbRouteDetails =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_WMB_ROUTE_DETAILS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetWmbRouteDetails

type PostDriverFleetGetNearbyDrivers =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_NEARBY_DRIVERS"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetGetNearbyDrivers

type PostDriverDashboardFleetTrackDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_TRACK_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverDashboardFleetTrackDriver

type GetDriverDashboardInternalHelperGetFleetOwnerId = API.Types.ProviderPlatform.Fleet.Driver.GetDriverDashboardInternalHelperGetFleetOwnerId

type GetDriverDashboardInternalHelperGetFleetOwnerIds = API.Types.ProviderPlatform.Fleet.Driver.GetDriverDashboardInternalHelperGetFleetOwnerIds

type GetDriverFleetStatus = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_STATUS" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetStatus

type PostDriverFleetLocationList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_LOCATION_LIST"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetLocationList

type PostDriverFleetGetDriverDetails =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_DRIVER_DETAILS"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetGetDriverDetails

type PostDriverFleetGetNearbyDriversV2 =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_NEARBY_DRIVERS_V2"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetGetNearbyDriversV2

type GetDriverFleetDashboardAnalyticsAllTime =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DASHBOARD_ANALYTICS_ALL_TIME"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDashboardAnalyticsAllTime

type GetDriverFleetDashboardAnalytics =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DASHBOARD_ANALYTICS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDashboardAnalytics

type PostDriverFleetDashboardAnalyticsCache =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DASHBOARD_ANALYTICS_CACHE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetDashboardAnalyticsCache

type PostDriverDashboardFleetEstimateRoute =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_ESTIMATE_ROUTE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverDashboardFleetEstimateRoute

type PostDriverFleetApproveDriver =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_APPROVE_DRIVER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetApproveDriver

type PostDriverFleetOnboardingLinkConsent =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ONBOARDING_LINK_CONSENT"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetOnboardingLinkConsent

type PostDriverFleetDriverUpdate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_UPDATE"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetDriverUpdate

type PostDriverFleetDriverChangeFleetOwner =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_CHANGE_FLEET_OWNER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetDriverChangeFleetOwner

type PostDriverFleetVehicleChangeFleetOwner =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_CHANGE_FLEET_OWNER"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetVehicleChangeFleetOwner

type GetDriverFleetDriverDetails =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_DETAILS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverDetails

type PostDriverFleetTripTransactionsV2 =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_TRIP_TRANSACTIONS_V2"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetTripTransactionsV2

type GetDriverFleetVehicleListStats =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_VEHICLE_LIST_STATS"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetVehicleListStats

type GetDriverFleetDriverOnboardedDriversAndUnlinkedVehicles =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_DRIVER_ONBOARDED_DRIVERS_AND_UNLINKED_VEHICLES"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetDriverOnboardedDriversAndUnlinkedVehicles

type GetDriverFleetStatusSummary =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_STATUS_SUMMARY"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetStatusSummary

type GetDriverFleetScheduledBookingList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/GET_DRIVER_FLEET_SCHEDULED_BOOKING_LIST"
    :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverFleetScheduledBookingList

type PostDriverFleetScheduledBookingAssign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_ASSIGN"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetScheduledBookingAssign

type PostDriverFleetScheduledBookingCancel =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_CANCEL"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetScheduledBookingCancel

type PostDriverFleetScheduledBookingReassign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_REASSIGN"
    :> API.Types.ProviderPlatform.Fleet.Driver.PostDriverFleetScheduledBookingReassign

type GetDriverVehicleInfo = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/GET_DRIVER_VEHICLE_INFO" :> API.Types.ProviderPlatform.Fleet.Driver.GetDriverVehicleInfo

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getDriverFleetAccessList merchantId city :<|> getDriverFleetOwnerList merchantId city :<|> postDriverFleetAccessSelect merchantId city :<|> postDriverFleetV2AccessSelect merchantId city :<|> postDriverFleetV2AccessMultiOwnerIdSelect merchantId city :<|> postDriverFleetAddVehicles merchantId city :<|> postDriverAddRidePayoutAccountNumber merchantId city :<|> postDriverFleetAddVehicle merchantId city :<|> getDriverFleetGetDriverRequests merchantId city :<|> postDriverFleetRespondDriverRequest merchantId city :<|> postDriverFleetAddRCWithoutDriver merchantId city :<|> getDriverFleetGetAllVehicle merchantId city :<|> getDriverFleetGetAllDriver merchantId city :<|> getDriverFleetGetAllBadge merchantId city :<|> postDriverFleetUnlink merchantId city :<|> postDriverFleetRemoveVehicle merchantId city :<|> postDriverFleetCashRideUpdate merchantId city :<|> getDriverFleetConfig merchantId city :<|> postDriverFleetConfigUpdate merchantId city :<|> getDriverFleetDriverAutoAssign merchantId city :<|> postDriverFleetDriverAutoAssign merchantId city :<|> postDriverFleetRemoveDriver merchantId city :<|> getDriverFleetTotalEarning merchantId city :<|> getDriverFleetVehicleEarning merchantId city :<|> getDriverFleetDriverEarning merchantId city :<|> getDriverFleetBookings merchantId city :<|> getDriverFleetAssignments merchantId city :<|> getDriverFleetDriverVehicleAssociation merchantId city :<|> getDriverFleetDriverListStats merchantId city :<|> getDriverFleetDriverAssociation merchantId city :<|> getDriverFleetVehicleAssociation merchantId city :<|> postDriverFleetVehicleEdit merchantId city :<|> postDriverFleetVehicleDriverRcStatus merchantId city :<|> postDriverUpdateFleetOwnerInfo merchantId city :<|> getDriverFleetOwnerInfo merchantId city :<|> getDriverFleetOperatorInfo merchantId city :<|> postDriverFleetSendJoiningOtp merchantId city :<|> postDriverFleetVerifyJoiningOtp merchantId city :<|> getDriverFleetRoutes merchantId city :<|> getDriverFleetPossibleRoutes merchantId city :<|> postDriverFleetTripPlanner merchantId city :<|> getDriverFleetTripTransactions merchantId city :<|> postDriverFleetAddDrivers merchantId city :<|> postDriverFleetAddDriverBusRouteMapping merchantId city :<|> postDriverFleetLinkRCWithDriver merchantId city :<|> postDriverDashboardFleetWmbTripEnd merchantId city :<|> getDriverDashboardFleetTripWaypoints merchantId city :<|> getDriverFleetWmbRouteDetails merchantId city :<|> postDriverFleetGetNearbyDrivers merchantId city :<|> postDriverDashboardFleetTrackDriver merchantId city :<|> getDriverDashboardInternalHelperGetFleetOwnerId merchantId city :<|> getDriverDashboardInternalHelperGetFleetOwnerIds merchantId city :<|> getDriverFleetStatus merchantId city :<|> postDriverFleetLocationList merchantId city :<|> postDriverFleetGetDriverDetails merchantId city :<|> postDriverFleetGetNearbyDriversV2 merchantId city :<|> getDriverFleetDashboardAnalyticsAllTime merchantId city :<|> getDriverFleetDashboardAnalytics merchantId city :<|> postDriverFleetDashboardAnalyticsCache merchantId city :<|> postDriverDashboardFleetEstimateRoute merchantId city :<|> postDriverFleetApproveDriver merchantId city :<|> postDriverFleetOnboardingLinkConsent merchantId city :<|> postDriverFleetDriverUpdate merchantId city :<|> postDriverFleetDriverChangeFleetOwner merchantId city :<|> postDriverFleetVehicleChangeFleetOwner merchantId city :<|> getDriverFleetDriverDetails merchantId city :<|> postDriverFleetTripTransactionsV2 merchantId city :<|> getDriverFleetVehicleListStats merchantId city :<|> getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles merchantId city :<|> getDriverFleetStatusSummary merchantId city :<|> getDriverFleetScheduledBookingList merchantId city :<|> postDriverFleetScheduledBookingAssign merchantId city :<|> postDriverFleetScheduledBookingCancel merchantId city :<|> postDriverFleetScheduledBookingReassign merchantId city :<|> getDriverVehicleInfo merchantId city

getDriverFleetAccessList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetOwnerListRes)))
getDriverFleetAccessList merchantShortId opCity dashboardUser fleetMemberId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetAccessList merchantShortId opCity fleetMemberId
    )

getDriverFleetOwnerList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ApprovalStatusFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2.FleetType -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler [API.Types.ProviderPlatform.Fleet.Driver.FleetOwnerListItem])))))))))))))
getDriverFleetOwnerList merchantShortId opCity dashboardUser approvalStatus blocked enabled fleetType fromDate limit mbSearchString offset onlyEnabled toDate verified =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetOwnerList merchantShortId opCity approvalStatus blocked enabled fleetType fromDate limit mbSearchString offset onlyEnabled toDate verified
    )

postDriverFleetAccessSelect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Bool -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))))
postDriverFleetAccessSelect merchantShortId opCity dashboardUser fleetOwnerId fleetMemberId onlySingle enable =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ACCESS_SELECT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetAccessSelect merchantShortId opCity fleetOwnerId fleetMemberId onlySingle enable
    )

postDriverFleetV2AccessSelect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Bool -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))))
postDriverFleetV2AccessSelect merchantShortId opCity dashboardUser fleetMemberId fleetOwnerId groupCode onlyCurrent enable =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_V2_ACCESS_SELECT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetV2AccessSelect merchantShortId opCity fleetMemberId fleetOwnerId groupCode onlyCurrent enable
    )

postDriverFleetV2AccessMultiOwnerIdSelect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Bool -> (API.Types.ProviderPlatform.Fleet.Driver.MultiOwnerSelect -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))))
postDriverFleetV2AccessMultiOwnerIdSelect merchantShortId opCity dashboardUser fleetMemberId onlyCurrent enable req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_V2_ACCESS_MULTI_OWNER_ID_SELECT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetV2AccessMultiOwnerIdSelect merchantShortId opCity fleetMemberId onlyCurrent enable req
    )

postDriverFleetAddVehicles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.CreateVehiclesReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.APISuccessWithUnprocessedEntities))))
postDriverFleetAddVehicles merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_VEHICLES" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetAddVehicles merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverAddRidePayoutAccountNumber :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.AddRidePayoutAccountNumberReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverAddRidePayoutAccountNumber merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_ADD_RIDE_PAYOUT_ACCOUNT_NUMBER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverAddRidePayoutAccountNumber merchantShortId opCity req
    )

postDriverFleetAddVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Dashboard.Common.Role -> (API.Types.ProviderPlatform.Fleet.Driver.AddVehicleReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))))
postDriverFleetAddVehicle merchantShortId opCity dashboardUser mobileNo countryCode fleetOwnerId mbRole req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_VEHICLE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetAddVehicle merchantShortId opCity dashboardUser mobileNo countryCode fleetOwnerId mbRole req
    )

getDriverFleetGetDriverRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestType.AlertRequestType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverRequestRespT))))))))))))
getDriverFleetGetDriverRequests merchantShortId opCity dashboardUser mbFrom mbTo mbRequestType mbRouteCode mbDriverId mbBadgeName mbFleetOwnerId mbalertStatus mbLimit mbOffset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetGetDriverRequests merchantShortId opCity mbFrom mbTo mbRequestType mbRouteCode mbDriverId mbBadgeName mbFleetOwnerId mbalertStatus mbLimit mbOffset
    )

postDriverFleetRespondDriverRequest :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.RequestRespondReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetRespondDriverRequest merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_RESPOND_DRIVER_REQUEST" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetRespondDriverRequest merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetAddRCWithoutDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Dashboard.ProviderPlatform.Management.DriverRegistration.RegisterRCReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetAddRCWithoutDriver merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_RC_WITHOUT_DRIVER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetAddRCWithoutDriver merchantShortId opCity dashboardUser fleetOwnerId req
    )

getDriverFleetGetAllVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ApprovalStatusFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.ListVehicleResT))))))))))))
getDriverFleetGetAllVehicle merchantShortId opCity dashboardUser mblimit mboffset mbRegNumberString mbFleetOwnerId mbIsActive mbMemberPersonId mbSendDriverMobileNumber verified approvalStatus isRcActive =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetGetAllVehicle merchantShortId opCity dashboardUser mblimit mboffset mbRegNumberString mbFleetOwnerId mbIsActive mbMemberPersonId mbSendDriverMobileNumber verified approvalStatus isRcActive
    )

getDriverFleetGetAllDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ApprovalStatusFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.OnboardingAs -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetListDriverResT))))))))))))))))
getDriverFleetGetAllDriver merchantShortId opCity dashboardUser mblimit mboffset mbMobileNumberString mbNameString mbSearchString mbFleetOwnerId mbIsActive mbMemberPersonId verified approvalStatus enabled blocked onboardingAs fleetDriverAssociationConsent =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetGetAllDriver merchantShortId opCity dashboardUser mblimit mboffset mbMobileNumberString mbNameString mbSearchString mbFleetOwnerId mbIsActive mbMemberPersonId verified approvalStatus enabled blocked onboardingAs fleetDriverAssociationConsent
    )

getDriverFleetGetAllBadge :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Domain.Types.FleetBadgeType.FleetBadgeType -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetBadgeResT)))))))))
getDriverFleetGetAllBadge merchantShortId opCity dashboardUser mblimit mboffset mbSearchString mbFleetOwnerId mbBadgeType mbIsActive mbMemberPersonId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetGetAllBadge merchantShortId opCity mblimit mboffset mbSearchString mbFleetOwnerId mbBadgeType mbIsActive mbMemberPersonId
    )

postDriverFleetUnlink :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverFleetUnlink merchantShortId opCity dashboardUser driverId vehicleNo fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_UNLINK" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetUnlink merchantShortId opCity dashboardUser driverId vehicleNo fleetOwnerId
    )

postDriverFleetRemoveVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetRemoveVehicle merchantShortId opCity dashboardUser vehicleNo fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_REMOVE_VEHICLE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetRemoveVehicle merchantShortId opCity dashboardUser vehicleNo fleetOwnerId
    )

postDriverFleetCashRideUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.UpdateCashRideReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetCashRideUpdate merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_CASH_RIDE_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetCashRideUpdate merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) fleetOwnerId req
    )

getDriverFleetConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetDriverControlsConfigRes)))
getDriverFleetConfig merchantShortId opCity dashboardUser fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetConfig merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) fleetOwnerId
    )

postDriverFleetConfigUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.UpdateFleetDriverControlsConfigReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetConfigUpdate merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_CONFIG_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetConfigUpdate merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) fleetOwnerId req
    )

getDriverFleetDriverAutoAssign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverAutoAssignStatusRes))))
getDriverFleetDriverAutoAssign merchantShortId opCity dashboardUser driverId fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetDriverAutoAssign merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) driverId fleetOwnerId
    )

postDriverFleetDriverAutoAssign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.FleetDriverAutoAssignReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverFleetDriverAutoAssign merchantShortId opCity dashboardUser driverId fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_AUTO_ASSIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetDriverAutoAssign merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) driverId fleetOwnerId req
    )

postDriverFleetRemoveDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverFleetRemoveDriver merchantShortId opCity dashboardUser driverId fleetOwnerId operatorCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_REMOVE_DRIVER" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetRemoveDriver merchantShortId opCity dashboardUser driverId fleetOwnerId operatorCode
    )

getDriverFleetTotalEarning :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetTotalEarningResponse))))
getDriverFleetTotalEarning merchantShortId opCity dashboardUser from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetTotalEarning merchantShortId opCity dashboardUser from to
    )

getDriverFleetVehicleEarning :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetEarningListRes)))))))
getDriverFleetVehicleEarning merchantShortId opCity dashboardUser vehicleNo limit offset from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetVehicleEarning merchantShortId opCity dashboardUser vehicleNo limit offset from to
    )

getDriverFleetDriverEarning :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.SortOn -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetEarningListRes))))))))))
getDriverFleetDriverEarning merchantShortId opCity dashboardUser mobileCountryCode mobileNo limit offset from to sortDesc sortOn =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDriverEarning merchantShortId opCity dashboardUser mobileCountryCode mobileNo limit offset from to sortDesc sortOn
    )

getDriverFleetBookings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetBookingsInformationResponse))))))))))
getDriverFleetBookings merchantShortId opCity dashboardUser limit offset from to status vehicleNo searchByFleetOwnerId searchByTicketPlaceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetBookings merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) limit offset from to status vehicleNo searchByFleetOwnerId searchByTicketPlaceId
    )

getDriverFleetAssignments :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetBookingAssignmentsResponse)))))))))
getDriverFleetAssignments merchantShortId opCity dashboardUser limit offset from to vehicleNo mainAssignmentId bookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetAssignments merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) limit offset from to vehicleNo mainAssignmentId bookingId
    )

getDriverFleetDriverVehicleAssociation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DrivertoVehicleAssociationRes))))))))))
getDriverFleetDriverVehicleAssociation merchantShortId opCity dashboardUser limit offset countryCode phoneNo vehicleNo includeStats from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDriverVehicleAssociation merchantShortId opCity dashboardUser limit offset countryCode phoneNo vehicleNo includeStats from to
    )

getDriverFleetDriverListStats :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.FleetDriverListStatsSortOn -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.FleetDriverStatsResponseType -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetDriverStatsListRes)))))))))))))
getDriverFleetDriverListStats merchantShortId opCity dashboardUser from to fleetOwnerId search driverNumber driverPhoneCountryCode limit offset sortDesc sortOn responseType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDriverListStats merchantShortId opCity dashboardUser from to fleetOwnerId search driverNumber driverPhoneCountryCode limit offset sortDesc sortOn responseType
    )

getDriverFleetDriverAssociation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.DriverMode -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DrivertoVehicleAssociationResT)))))))))))))))))))))))
getDriverFleetDriverAssociation merchantShortId opCity dashboardUser isActive limit offset countryCode phoneNo includeStats from to status name mbSearchString fleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner hasRequestReason mbServiceTier enabled approved driverId pickLatestDoc =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDriverAssociation merchantShortId opCity dashboardUser isActive limit offset countryCode phoneNo includeStats from to status name mbSearchString fleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner hasRequestReason mbServiceTier enabled approved driverId pickLatestDoc
    )

getDriverFleetVehicleAssociation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.FleetVehicleStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DrivertoVehicleAssociationResT)))))))))))))))))
getDriverFleetVehicleAssociation merchantShortId opCity dashboardUser limit offset vehicleNo includeStats from to status mbSearchString statusAwareVehicleNo fleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner approved pickLatestDoc =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetVehicleAssociation merchantShortId opCity dashboardUser limit offset vehicleNo includeStats from to status mbSearchString statusAwareVehicleNo fleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner approved pickLatestDoc
    )

postDriverFleetVehicleEdit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.EditVehicleReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))))
postDriverFleetVehicleEdit merchantShortId opCity dashboardUser fleetOwnerId driverId vehicleNo rcId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_EDIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetVehicleEdit merchantShortId opCity dashboardUser fleetOwnerId driverId vehicleNo rcId req
    )

postDriverFleetVehicleDriverRcStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.RCStatusReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverFleetVehicleDriverRcStatus merchantShortId opCity dashboardUser driverId fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_DRIVER_RC_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetVehicleDriverRcStatus merchantShortId opCity dashboardUser driverId fleetOwnerId req
    )

postDriverUpdateFleetOwnerInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.UpdateFleetOwnerInfoReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverUpdateFleetOwnerInfo merchantShortId opCity dashboardUser driverId fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_UPDATE_FLEET_OWNER_INFO" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverUpdateFleetOwnerInfo merchantShortId opCity dashboardUser driverId fleetOwnerId req
    )

getDriverFleetOwnerInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetOwnerInfoRes)))
getDriverFleetOwnerInfo merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetOwnerInfo merchantShortId opCity driverId
    )

getDriverFleetOperatorInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetOwnerInfoRes))))))
getDriverFleetOperatorInfo merchantShortId opCity dashboardUser mobileCountryCode mobileNumber personId walletId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetOperatorInfo merchantShortId opCity dashboardUser mobileCountryCode mobileNumber personId walletId
    )

postDriverFleetSendJoiningOtp :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Dashboard.ProviderPlatform.Management.DriverRegistration.AuthReq -> Environment.FlowHandler Dashboard.ProviderPlatform.Management.DriverRegistration.AuthRes))))
postDriverFleetSendJoiningOtp merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SEND_JOINING_OTP" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetSendJoiningOtp merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetVerifyJoiningOtp :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.VerifyFleetJoiningOtpReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverFleetVerifyJoiningOtp merchantShortId opCity dashboardUser authId fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VERIFY_JOINING_OTP" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetVerifyJoiningOtp merchantShortId opCity dashboardUser authId fleetOwnerId req
    )

getDriverFleetRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.RouteAPIResp)))))))
getDriverFleetRoutes merchantShortId opCity dashboardUser mbCurrentLocation mbSearchString fleetOwnerId limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetRoutes merchantShortId opCity dashboardUser mbCurrentLocation mbSearchString fleetOwnerId limit offset
    )

getDriverFleetPossibleRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.RouteAPIResp))))
getDriverFleetPossibleRoutes merchantShortId opCity dashboardUser fleetOwnerId startStopCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetPossibleRoutes merchantShortId opCity dashboardUser fleetOwnerId startStopCode
    )

postDriverFleetTripPlanner :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.TripPlannerReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetTripPlanner merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_TRIP_PLANNER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetTripPlanner merchantShortId opCity dashboardUser fleetOwnerId req
    )

getDriverFleetTripTransactions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.TripTransactionRespT))))))))))
getDriverFleetTripTransactions merchantShortId opCity dashboardUser driverId mbFrom mbTo mbVehicleNumber fleetOwnerId mbMemberPersonId limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetTripTransactions merchantShortId opCity driverId mbFrom mbTo mbVehicleNumber fleetOwnerId mbMemberPersonId limit offset
    )

postDriverFleetAddDrivers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.CreateDriversReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.AddDriversResp))))
postDriverFleetAddDrivers merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_DRIVERS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetAddDrivers merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetAddDriverBusRouteMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.CreateDriverBusRouteMappingReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.APISuccessWithUnprocessedEntities))))
postDriverFleetAddDriverBusRouteMapping merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ADD_DRIVER_BUS_ROUTE_MAPPING" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetAddDriverBusRouteMapping merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetLinkRCWithDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.LinkRCWithDriverForFleetReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetLinkRCWithDriver merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_LINK_RC_WITH_DRIVER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetLinkRCWithDriver merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverDashboardFleetWmbTripEnd :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.TripTransaction -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Dashboard.Common.ActionSource -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverDashboardFleetWmbTripEnd merchantShortId opCity dashboardUser tripTransactionId fleetOwnerId terminationSource =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_WMB_TRIP_END" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverDashboardFleetWmbTripEnd merchantShortId opCity dashboardUser tripTransactionId fleetOwnerId terminationSource
    )

getDriverDashboardFleetTripWaypoints :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.TripTransaction -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.TripTransactionWaypointsRes))))))
getDriverDashboardFleetTripWaypoints merchantShortId opCity dashboardUser tripTransactionId fleetOwnerId liteMode memberPersonId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverDashboardFleetTripWaypoints merchantShortId opCity tripTransactionId fleetOwnerId liteMode memberPersonId
    )

getDriverFleetWmbRouteDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.RouteDetails))))
getDriverFleetWmbRouteDetails merchantShortId opCity dashboardUser routeCode fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetWmbRouteDetails merchantShortId opCity dashboardUser routeCode fleetOwnerId
    )

postDriverFleetGetNearbyDrivers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.NearbyDriverReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.NearbyDriverRespT)))
postDriverFleetGetNearbyDrivers merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_NEARBY_DRIVERS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetGetNearbyDrivers merchantShortId opCity dashboardUser req
    )

postDriverDashboardFleetTrackDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.TrackDriverLocationsReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.TrackDriverLocationsRes))))
postDriverDashboardFleetTrackDriver merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_TRACK_DRIVER" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverDashboardFleetTrackDriver merchantShortId opCity dashboardUser fleetOwnerId req
    )

getDriverDashboardInternalHelperGetFleetOwnerId :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Prelude.Text)))
getDriverDashboardInternalHelperGetFleetOwnerId merchantShortId opCity mbFleetOwnerId memberPersonId = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Fleet.Driver.getDriverDashboardInternalHelperGetFleetOwnerId merchantShortId opCity mbFleetOwnerId memberPersonId

getDriverDashboardInternalHelperGetFleetOwnerIds :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler [(Kernel.Prelude.Text, Kernel.Prelude.Text)])))
getDriverDashboardInternalHelperGetFleetOwnerIds merchantShortId opCity mbFleetOwnerId memberPersonId = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Fleet.Driver.getDriverDashboardInternalHelperGetFleetOwnerIds merchantShortId opCity mbFleetOwnerId memberPersonId

getDriverFleetStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverStatusRes)))
getDriverFleetStatus merchantShortId opCity dashboardUser fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetStatus merchantShortId opCity dashboardUser fleetOwnerId
    )

postDriverFleetLocationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.DriverLocationListReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverLocationListResp)))
postDriverFleetLocationList merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_LOCATION_LIST" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetLocationList merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postDriverFleetGetDriverDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.DriverDetailsReq -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverDetailsResp)))
postDriverFleetGetDriverDetails merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_DRIVER_DETAILS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetGetDriverDetails merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postDriverFleetGetNearbyDriversV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.NearbyDriversReqV2 -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.NearbyDriversRespTV2)))
postDriverFleetGetNearbyDriversV2 merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_GET_NEARBY_DRIVERS_V2" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetGetNearbyDriversV2 merchantShortId opCity dashboardUser req
    )

getDriverFleetDashboardAnalyticsAllTime :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.AllTimeFleetAnalyticsRes)))
getDriverFleetDashboardAnalyticsAllTime merchantShortId opCity dashboardUser fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDashboardAnalyticsAllTime merchantShortId opCity dashboardUser fleetOwnerId
    )

getDriverFleetDashboardAnalytics :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.FleetAnalyticsResponseType -> (Data.Time.Day -> (Data.Time.Day -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetAnalyticsRes))))))
getDriverFleetDashboardAnalytics merchantShortId opCity dashboardUser fleetOwnerId responseType from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDashboardAnalytics merchantShortId opCity dashboardUser fleetOwnerId responseType from to
    )

postDriverFleetDashboardAnalyticsCache :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.FleetDashboardAnalyticsCacheReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverFleetDashboardAnalyticsCache merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DASHBOARD_ANALYTICS_CACHE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetDashboardAnalyticsCache merchantShortId opCity req
    )

postDriverDashboardFleetEstimateRoute :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.EstimateRouteReq -> Environment.FlowHandler Kernel.External.Maps.GetRoutesResp))))
postDriverDashboardFleetEstimateRoute merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_DASHBOARD_FLEET_ESTIMATE_ROUTE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverDashboardFleetEstimateRoute merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetApproveDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.ApproveDriverReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverFleetApproveDriver merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_APPROVE_DRIVER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetApproveDriver merchantShortId opCity dashboardUser req
    )

postDriverFleetOnboardingLinkConsent :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.OnboardingLinkConsentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetOnboardingLinkConsent merchantShortId opCity dashboardUser fleetOwnerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_ONBOARDING_LINK_CONSENT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetOnboardingLinkConsent merchantShortId opCity dashboardUser fleetOwnerId req
    )

postDriverFleetDriverUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (API.Types.ProviderPlatform.Fleet.Driver.UpdateDriverReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetDriverUpdate merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.postDriverFleetDriverUpdate merchantShortId opCity dashboardUser driverId req
    )

postDriverFleetDriverChangeFleetOwner :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (API.Types.ProviderPlatform.Fleet.Driver.ChangeFleetOwnerReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetDriverChangeFleetOwner merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_DRIVER_CHANGE_FLEET_OWNER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetDriverChangeFleetOwner merchantShortId opCity driverId req
    )

postDriverFleetVehicleChangeFleetOwner :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Fleet.Driver.ChangeFleetOwnerReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverFleetVehicleChangeFleetOwner merchantShortId opCity dashboardUser rcNo req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_VEHICLE_CHANGE_FLEET_OWNER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetVehicleChangeFleetOwner merchantShortId opCity rcNo req
    )

getDriverFleetDriverDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.DriverDetailsRes)))
getDriverFleetDriverDetails merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetDriverDetails merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) driverId
    )

postDriverFleetTripTransactionsV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Driver.TripStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.TripTransactionRespT))))))))))))
postDriverFleetTripTransactionsV2 merchantShortId opCity dashboardUser mbFrom mbTo mbVehicleNumber fleetOwnerId mbMemberPersonId mbStatus mbDriverId mbDutyType limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_TRIP_TRANSACTIONS_V2" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetTripTransactionsV2 merchantShortId opCity mbFrom mbTo mbVehicleNumber fleetOwnerId mbMemberPersonId mbStatus mbDriverId mbDutyType limit offset
    )

getDriverFleetVehicleListStats :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Data.Time.Day -> (Data.Time.Day -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetVehicleStatsRes))))))))
getDriverFleetVehicleListStats merchantShortId opCity dashboardUser fleetOwnerId vehicleNo limit offset from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetVehicleListStats merchantShortId opCity dashboardUser fleetOwnerId vehicleNo limit offset from to
    )

getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.OnboardedDriversAndUnlinkedVehiclesRes)))))
getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles merchantShortId opCity dashboardUser fleetOwnerId limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles merchantShortId opCity dashboardUser fleetOwnerId limit offset
    )

getDriverFleetStatusSummary :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.EntityOperationType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.StatusSummaryResponse))))
getDriverFleetStatusSummary merchantShortId opCity dashboardUser entityOperationType fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverFleetStatusSummary merchantShortId opCity dashboardUser entityOperationType fleetOwnerId
    )

getDriverFleetScheduledBookingList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Dashboard.Common.TripCategory -> (Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.FleetScheduledBookingListRes))))))))
getDriverFleetScheduledBookingList merchantShortId opCity dashboardUser limit offset from to tripCategory currentLocation =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.getDriverFleetScheduledBookingList merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) limit offset from to tripCategory currentLocation
    )

postDriverFleetScheduledBookingAssign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.AssignScheduledBookingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverFleetScheduledBookingAssign merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_ASSIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetScheduledBookingAssign merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postDriverFleetScheduledBookingCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.CancelScheduledBookingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverFleetScheduledBookingCancel merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_CANCEL" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetScheduledBookingCancel merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postDriverFleetScheduledBookingReassign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Fleet.Driver.ReassignScheduledBookingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverFleetScheduledBookingReassign merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/DRIVER/POST_DRIVER_FLEET_SCHEDULED_BOOKING_REASSIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Driver.postDriverFleetScheduledBookingReassign merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

getDriverVehicleInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Driver.VehicleInfo))))
getDriverVehicleInfo merchantShortId opCity dashboardUser vehicleNo rcId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Driver.getDriverVehicleInfo merchantShortId opCity dashboardUser vehicleNo rcId
    )
