{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Per-endpoint authorization for dashboard routes served directly by
-- driver-app.
--
-- The dashboard's own combinator carries the endpoint identity as three
-- promoted 'UserActionType' constructors. Those types live in the dashboard's
-- API packages, which an application server cannot depend on, so here the same
-- identity is carried as a type-level string -- the exact value stored in
-- @capability_endpoint.endpoint_id@:
--
-- > DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/GEOHASH_AREA/GET_GEOHASH_AREA_LIST"
--
-- Contrast with 'Tools.Auth.DashboardTokenAuth', which is applied per API tree,
-- compares one shared static token, and authorizes nothing.
module Tools.Auth.DashboardUserAuth
  ( DashboardUserAuth,
    VerifyDashboardUser,
    DashboardUserAuthS2S,
    VerifyDashboardUserS2S,
    verifyDashboardUserS2SAction,
    EndpointId,
    verifyDashboardUserAction,
    auditDashboardAction,
    DashboardUser,
    -- Handler-entry merchant/city authorization (one-token-per-person). The
    -- generated handler calls this first, passing the verified operator and its
    -- own typed merchant/city Capture args. Re-exported here so generated
    -- modules resolve it the same way they already resolve auditDashboardAction.
    enforceMerchantCityAccessForUser,
    -- Re-exported so the generated DashboardAuth modules can fill in
    -- session-derived path captures without importing a second module.
    requestorFleetFlag,
    dashboardRequestorId,
    requestorHasFleetMemberHierarchy,
    requestorIsFleetOwner,
    requestorIsFleetSide,
    checkFleetOwnerVerification,
    resolveRequestorTopic,
    updateDashboardPersonRole,
    dashboardRequestorIdForDriver,
    dashboardRequestorName,
    dashboardRequestorEmail,
    updateDashboardPersonVerified,
    syncDashboardPersonVerified,
    DashboardAccountVerification,
    validateDashboardAccountVerification,
    applyDashboardAccountVerification,
    FleetOwnerRegistration (..),
    beginFleetOwnerRegistration,
    completeFleetOwnerRegistration,
    fleetOwnerRoleSwitch,
    setFleetOwnerRole,
    requestorCityAccess,
    requestorHasCapability,
    module Reexport,
  )
where

import Data.Singletons (SingI, fromSing, sing)
import qualified Data.Text as T
import "lib-dashboard" Domain.Types.ServerName as Reexport (ServerName (..))
import qualified "lib-dashboard" Domain.Types.ServerName as DSN
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Kernel.Prelude
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl (..))
import Kernel.Utils.Servant.HeaderAuth (VerificationMethod (..))
import Servant
import Tools.Auth.DashboardUser (DashboardAccountVerification, DashboardAuthFlow, DashboardS2SAuthFlow, DashboardUser, FleetOwnerRegistration (..), applyDashboardAccountVerification, auditDashboardAction, beginFleetOwnerRegistration, checkFleetOwnerVerification, completeFleetOwnerRegistration, dashboardRequestorEmail, dashboardRequestorId, dashboardRequestorIdForDriver, dashboardRequestorName, enforceMerchantCityAccessForUser, fleetOwnerRoleSwitch, requestorCityAccess, requestorFleetFlag, requestorHasCapability, requestorHasFleetMemberHierarchy, requestorIsFleetOwner, requestorIsFleetSide, resolveRequestorTopic, setFleetOwnerRole, syncDashboardPersonVerified, updateDashboardPersonRole, updateDashboardPersonVerified, validateDashboardAccountVerification)
import qualified Tools.Auth.DashboardUser as DashboardUser
import "lib-dashboard" Tools.Servant.HeaderAuth

-- | Verifies the operator's session and enforces the capability registered for
-- this endpoint. The handler receives the resolved 'DashboardUser'.
type DashboardUserAuth (serverName :: DSN.ServerName) (endpointId :: Symbol) =
  HeaderAuthWithPayload "token" VerifyDashboardUser (EndpointId serverName endpointId)

data VerifyDashboardUser

-- | Which server and which endpoint, both fixed at the type level.
data EndpointId (serverName :: DSN.ServerName) (endpointId :: Symbol)

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (DashboardUserAuth sn eid :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

instance VerificationMethod VerifyDashboardUser where
  type VerificationResult VerifyDashboardUser = DashboardUser
  verificationDescription =
    "Verifies a dashboard operator's session and their capability for this endpoint."

instance VerificationMethodWithPayload VerifyDashboardUser where
  type VerificationPayloadType VerifyDashboardUser = (DSN.ServerName, Text)

instance
  forall (sn :: DSN.ServerName) (eid :: Symbol).
  (SingI sn, KnownSymbol eid) =>
  VerificationPayload (DSN.ServerName, Text) (EndpointId sn eid)
  where
  toPayloadType _ = (fromSing (sing @sn), T.pack (symbolVal (Proxy @eid)))

verifyDashboardUserAction ::
  DashboardAuthFlow m r =>
  VerificationActionWithPayload VerifyDashboardUser m
verifyDashboardUserAction =
  VerificationActionWithPayload $ \(serverName, endpointId) pathSegments token ->
    DashboardUser.verifyDashboardUser serverName endpointId pathSegments token

-- | Like 'DashboardUserAuth' (same DashboardUser result) but also accepts a static x-api-key.
-- The generator emits this for endpoints flagged @s2sAccessible@; others reject keys.
type DashboardUserAuthS2S (serverName :: DSN.ServerName) (endpointId :: Symbol) =
  HeaderAuthS2SWithPayload VerifyDashboardUserS2S (EndpointId serverName endpointId)

data VerifyDashboardUserS2S

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (DashboardUserAuthS2S sn eid :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

instance VerificationMethod VerifyDashboardUserS2S where
  type VerificationResult VerifyDashboardUserS2S = DashboardUser
  verificationDescription =
    "Verifies a dashboard S2S static api-key (or an operator session) and the capability for this endpoint."

instance VerificationMethodWithPayload VerifyDashboardUserS2S where
  type VerificationPayloadType VerifyDashboardUserS2S = (DSN.ServerName, Text)

verifyDashboardUserS2SAction ::
  DashboardS2SAuthFlow m r =>
  VerificationActionWithPayloadS2S VerifyDashboardUserS2S m
verifyDashboardUserS2SAction =
  VerificationActionWithPayloadS2S $ \(serverName, endpointId) pathSegments mbApiKey mbToken mbXff ->
    DashboardUser.verifyDashboardUserS2S serverName endpointId pathSegments mbApiKey mbToken mbXff
