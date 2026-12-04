{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.ScheduledBooking
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.ScheduledBooking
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

type API = "scheduledBooking" :> (GetScheduledBookingList :<|> GetScheduledBookingCityWiseCount :<|> GetScheduledBookingInfo :<|> GetScheduledBookingDriverDistance :<|> GetScheduledBookingNearbyDrivers :<|> PostScheduledBookingAssign :<|> PostScheduledBookingUnassign :<|> PostScheduledBookingOpsNote)

type GetScheduledBookingList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/GET_SCHEDULED_BOOKING_LIST"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.GetScheduledBookingList

type GetScheduledBookingCityWiseCount =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/GET_SCHEDULED_BOOKING_CITY_WISE_COUNT"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.GetScheduledBookingCityWiseCount

type GetScheduledBookingInfo =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/GET_SCHEDULED_BOOKING_INFO"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.GetScheduledBookingInfo

type GetScheduledBookingDriverDistance =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/GET_SCHEDULED_BOOKING_DRIVER_DISTANCE"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.GetScheduledBookingDriverDistance

type GetScheduledBookingNearbyDrivers =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/GET_SCHEDULED_BOOKING_NEARBY_DRIVERS"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.GetScheduledBookingNearbyDrivers

type PostScheduledBookingAssign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_ASSIGN"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.PostScheduledBookingAssign

type PostScheduledBookingUnassign =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_UNASSIGN"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.PostScheduledBookingUnassign

type PostScheduledBookingOpsNote =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_OPS_NOTE"
    :> API.Types.ProviderPlatform.Management.ScheduledBooking.PostScheduledBookingOpsNote

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getScheduledBookingList merchantId city :<|> getScheduledBookingCityWiseCount merchantId city :<|> getScheduledBookingInfo merchantId city :<|> getScheduledBookingDriverDistance merchantId city :<|> getScheduledBookingNearbyDrivers merchantId city :<|> postScheduledBookingAssign merchantId city :<|> postScheduledBookingUnassign merchantId city :<|> postScheduledBookingOpsNote merchantId city

getScheduledBookingList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.AssignmentStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingListRes)))))))))))))
getScheduledBookingList merchantShortId opCity dashboardUser assignmentStatus customerPhoneNo driverCountryCode driverPhoneNo dropCategory from isHistory limit offset pickupArea to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.getScheduledBookingList merchantShortId opCity assignmentStatus customerPhoneNo driverCountryCode driverPhoneNo dropCategory from isHistory limit offset pickupArea to
    )

getScheduledBookingCityWiseCount :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingCityWiseCountRes))))
getScheduledBookingCityWiseCount merchantShortId opCity dashboardUser from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.getScheduledBookingCityWiseCount merchantShortId opCity from to (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

getScheduledBookingInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingInfoRes)))
getScheduledBookingInfo merchantShortId opCity dashboardUser transactionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.getScheduledBookingInfo merchantShortId opCity transactionId
    )

getScheduledBookingDriverDistance :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.DriverDistanceRes)))
getScheduledBookingDriverDistance merchantShortId opCity dashboardUser transactionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.getScheduledBookingDriverDistance merchantShortId opCity transactionId
    )

getScheduledBookingNearbyDrivers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriverSortBy -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriversRes))))))))))))
getScheduledBookingNearbyDrivers merchantShortId opCity dashboardUser transactionId limit maxCancellationRatePercent minCompletedRides minRating offset onlyFavourites radiusKm sortBy tags =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.getScheduledBookingNearbyDrivers merchantShortId opCity transactionId limit maxCancellationRatePercent minCompletedRides minRating offset onlyFavourites radiusKm sortBy tags
    )

postScheduledBookingAssign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.ScheduledBooking.AssignDriverReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postScheduledBookingAssign merchantShortId opCity dashboardUser transactionId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_ASSIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.postScheduledBookingAssign merchantShortId opCity transactionId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postScheduledBookingUnassign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postScheduledBookingUnassign merchantShortId opCity dashboardUser transactionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_UNASSIGN" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.postScheduledBookingUnassign merchantShortId opCity transactionId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postScheduledBookingOpsNote :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.ScheduledBooking.OpsNoteReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postScheduledBookingOpsNote merchantShortId opCity dashboardUser transactionId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/SCHEDULED_BOOKING/POST_SCHEDULED_BOOKING_OPS_NOTE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.ScheduledBooking.postScheduledBookingOpsNote merchantShortId opCity transactionId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )
