{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Search
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Search
import qualified "this" API.UI.Search
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Search
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "search" :> PostSearchRide

type PostSearchRide = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/SEARCH/POST_SEARCH_RIDE" :> API.Types.Dashboard.RideBooking.Search.PostSearchRide

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postSearchRide merchantId city

postSearchRide :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.UI.Search.SearchReq -> Environment.FlowHandler API.UI.Search.SearchResp))))
postSearchRide merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/SEARCH/POST_SEARCH_RIDE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Search.postSearchRide merchantShortId opCity customerId req
    )
