{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Dashboard routes served directly to an operator, bypassing
-- provider-dashboard.
--
-- Runs alongside 'API.Dashboard' rather than replacing it. That tree is still
-- reached through the proxy and is the type provider-dashboard derives its
-- client from, so it keeps its shape until provider-dashboard is retired. Both
-- trees call the same domain handlers in the meantime.
--
-- Each route here authenticates the operator's own session and enforces the
-- capability registered for that specific endpoint -- as opposed to
-- 'Tools.Auth.DashboardTokenAuth', which is per tree and compares one shared
-- static token.
--
-- Public URLs are unchanged: ingress maps the dashboard host's paths onto this
-- prefix, so the frontend does not move when a route migrates.
module API.DirectDashboard
  ( API,
    handler,
  )
where

import qualified API.Action.DashboardAuth.AppManagement as AppManagementDSL
import qualified API.Action.DashboardAuth.IncentiveJourney as IncentiveJourneyDSL
import qualified API.Action.DashboardAuth.IssueManagement as IssueManagementDSL
import qualified API.Action.DashboardAuth.Management as ManagementDSL
import qualified API.Action.DashboardAuth.RideBooking as RideBookingDSL
-- Orphan FromMultipart instances for AppManagement multipart endpoints. The
-- generated API.Types re-export for TransitOperator does not pull its
-- OrphanInstances module in (unlike TicketDashboard / MerchantOnboarding),
-- so the module serving the route has to import it for HasServer to resolve.
import API.Types.Dashboard.AppManagement.OrphanInstances.TransitOperator ()
import qualified API.Types.RiderPlatform.Management.Ride as RideAPI
import qualified Domain.Action.Dashboard.Ride as DRide
import qualified Domain.Types.Merchant as DM
import Environment
import Kernel.Prelude (($), (.))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common (withDashboardFlowHandlerAPI)
import Servant
import qualified Tools.ActorInfo

type API =
  "direct-dashboard"
    :> Capture "merchantId" (ShortId DM.Merchant)
    :> (MerchantScopedAPI :<|> CityScopedAPI)

type MerchantScopedAPI =
  "ride"
    :> ( RideAPI.GetShareRideInfo
           :<|> RideAPI.GetShareRideInfoByShortId
           :<|> RideAPI.GetRideTripRoute
           :<|> RideAPI.GetRidePickupRoute
       )

type CityScopedAPI =
  Capture "city" Context.City
    :> ( AppManagementDSL.API
           :<|> ManagementDSL.API
           -- provider-dashboard mounts this folder under an extra "rideBooking"
           -- segment on top of the one each module already carries. Mirroring that
           -- keeps the public path identical, so ingress is a prefix swap rather
           -- than a per-folder rewrite.
           :<|> ("rideBooking" :> RideBookingDSL.API)
           :<|> IssueManagementDSL.API
           :<|> IncentiveJourneyDSL.API
       )

handler :: FlowServer API
handler merchantId = merchantScopedHandler merchantId :<|> cityScopedHandler merchantId

merchantScopedHandler :: ShortId DM.Merchant -> FlowServer MerchantScopedAPI
merchantScopedHandler merchantId =
  (withDashboardFlowHandlerAPI . Tools.ActorInfo.withRequestIdActorInfo . DRide.getShareRideInfoForMerchant merchantId)
    :<|> (withDashboardFlowHandlerAPI . Tools.ActorInfo.withRequestIdActorInfo . DRide.getShareRideInfoByShortIdForMerchant merchantId)
    :<|> (\rideId lat lon -> withDashboardFlowHandlerAPI . Tools.ActorInfo.withRequestIdActorInfo $ DRide.getRideTripRouteForMerchant merchantId rideId lat lon)
    :<|> (\rideId lat lon -> withDashboardFlowHandlerAPI . Tools.ActorInfo.withRequestIdActorInfo $ DRide.getRidePickupRouteForMerchant merchantId rideId lat lon)

cityScopedHandler :: ShortId DM.Merchant -> FlowServer CityScopedAPI
cityScopedHandler merchantId city =
  AppManagementDSL.handler merchantId city
    :<|> ManagementDSL.handler merchantId city
    :<|> RideBookingDSL.handler merchantId city
    :<|> IssueManagementDSL.handler merchantId city
    :<|> IncentiveJourneyDSL.handler merchantId city
