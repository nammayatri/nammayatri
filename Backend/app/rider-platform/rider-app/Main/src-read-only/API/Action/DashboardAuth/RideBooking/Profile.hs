{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Profile
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Profile
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Profile
import qualified "this" Domain.Action.UI.Profile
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

type API = "profile" :> (GetProfileDetail :<|> PostProfileUpdate)

type GetProfileDetail = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/PROFILE/GET_PROFILE_DETAIL" :> API.Types.Dashboard.RideBooking.Profile.GetProfileDetail

type PostProfileUpdate = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/PROFILE/POST_PROFILE_UPDATE" :> API.Types.Dashboard.RideBooking.Profile.PostProfileUpdate

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getProfileDetail merchantId city :<|> postProfileUpdate merchantId city

getProfileDetail :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler Domain.Action.UI.Profile.ProfileRes)))
getProfileDetail merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Profile.getProfileDetail merchantShortId opCity customerId
    )

postProfileUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Domain.Action.UI.Profile.UpdateProfileReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postProfileUpdate merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/PROFILE/POST_PROFILE_UPDATE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Profile.postProfileUpdate merchantShortId opCity customerId req
    )
