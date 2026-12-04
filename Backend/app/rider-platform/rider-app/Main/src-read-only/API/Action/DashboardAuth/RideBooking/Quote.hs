{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Quote
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Quote
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Quote
import qualified "this" Domain.Action.UI.Quote
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.SearchRequest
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

type API = "quote" :> GetQuoteResult

type GetQuoteResult = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/QUOTE/GET_QUOTE_RESULT" :> API.Types.Dashboard.RideBooking.Quote.GetQuoteResult

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getQuoteResult merchantId city

getQuoteResult :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.SearchRequest.SearchRequest -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler Domain.Action.UI.Quote.GetQuotesRes))))
getQuoteResult merchantShortId opCity dashboardUser searchId customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Quote.getQuoteResult merchantShortId opCity searchId customerId
    )
