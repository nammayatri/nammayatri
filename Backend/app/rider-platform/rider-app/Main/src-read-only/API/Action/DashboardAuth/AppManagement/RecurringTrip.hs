{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.RecurringTrip
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.RecurringTrip
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.RecurringTrip
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.RecurringTrip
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

type API = "recurringTrip" :> (GetRecurringTripList :<|> GetRecurringTripMapPoints :<|> GetRecurringTripRequests :<|> PostRecurringTripRequestsReview)

type GetRecurringTripList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_LIST"
    :> API.Types.Dashboard.AppManagement.RecurringTrip.GetRecurringTripList

type GetRecurringTripMapPoints =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_MAP_POINTS"
    :> API.Types.Dashboard.AppManagement.RecurringTrip.GetRecurringTripMapPoints

type GetRecurringTripRequests =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_REQUESTS"
    :> API.Types.Dashboard.AppManagement.RecurringTrip.GetRecurringTripRequests

type PostRecurringTripRequestsReview =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/RECURRING_TRIP/POST_RECURRING_TRIP_REQUESTS_REVIEW"
    :> API.Types.Dashboard.AppManagement.RecurringTrip.PostRecurringTripRequestsReview

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getRecurringTripList merchantId city :<|> getRecurringTripMapPoints merchantId city :<|> getRecurringTripRequests merchantId city :<|> postRecurringTripRequestsReview merchantId city

getRecurringTripList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Kernel.Prelude.Maybe Domain.Types.RecurringTrip.RecurringTripStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.RecurringTrip.RecurringTripListResp
getRecurringTripList merchantShortId opCity dashboardUser programId status limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.RecurringTrip.getRecurringTripList merchantShortId opCity programId status limit offset
    )

getRecurringTripMapPoints :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.RecurringTrip.RecurringTripMapResp
getRecurringTripMapPoints merchantShortId opCity dashboardUser programId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.RecurringTrip.getRecurringTripMapPoints merchantShortId opCity programId
    )

getRecurringTripRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Domain.Types.RecurringTrip.RecurringTripStatus -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.RecurringTrip.RecurringRequestListResp
getRecurringTripRequests merchantShortId opCity dashboardUser status programId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.RecurringTrip.getRecurringTripRequests merchantShortId opCity status programId
    )

postRecurringTripRequestsReview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.RecurringTrip.RecurringRequestReviewReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRecurringTripRequestsReview merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/RECURRING_TRIP/POST_RECURRING_TRIP_REQUESTS_REVIEW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.RecurringTrip.postRecurringTripRequestsReview merchantShortId opCity req
    )
