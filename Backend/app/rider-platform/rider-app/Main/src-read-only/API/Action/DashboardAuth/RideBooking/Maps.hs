{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Maps
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Maps
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Maps
import qualified "this" Domain.Action.UI.Maps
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

type API = "maps" :> (PostMapsAutoComplete :<|> PostMapsGetPlaceDetails :<|> PostMapsGetPlaceName)

type PostMapsAutoComplete = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_AUTO_COMPLETE" :> API.Types.Dashboard.RideBooking.Maps.PostMapsAutoComplete

type PostMapsGetPlaceDetails = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_GET_PLACE_DETAILS" :> API.Types.Dashboard.RideBooking.Maps.PostMapsGetPlaceDetails

type PostMapsGetPlaceName = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_GET_PLACE_NAME" :> API.Types.Dashboard.RideBooking.Maps.PostMapsGetPlaceName

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postMapsAutoComplete merchantId city :<|> postMapsGetPlaceDetails merchantId city :<|> postMapsGetPlaceName merchantId city

postMapsAutoComplete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Domain.Action.UI.Maps.AutoCompleteReq -> Environment.FlowHandler Domain.Action.UI.Maps.AutoCompleteResp))))
postMapsAutoComplete merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_AUTO_COMPLETE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Maps.postMapsAutoComplete merchantShortId opCity customerId req
    )

postMapsGetPlaceDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Domain.Action.UI.Maps.GetPlaceDetailsReq -> Environment.FlowHandler Domain.Action.UI.Maps.GetPlaceDetailsResp))))
postMapsGetPlaceDetails merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_GET_PLACE_DETAILS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Maps.postMapsGetPlaceDetails merchantShortId opCity customerId req
    )

postMapsGetPlaceName :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Domain.Action.UI.Maps.GetPlaceNameReq -> Environment.FlowHandler Domain.Action.UI.Maps.GetPlaceNameResp))))
postMapsGetPlaceName merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MAPS/POST_MAPS_GET_PLACE_NAME" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Maps.postMapsGetPlaceName merchantShortId opCity customerId req
    )
