{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.Dashboard (DashboardAuth, DashboardAuthS2S, VerifyDashboard, VerifyDashboardS2S, verifyDashboardAction, verifyDashboardS2S, TokenInfo (..), module Reexport) where

import Data.Singletons.TH
import qualified Domain.Types.Person as DP
import Domain.Types.Role as Reexport (DashboardAccessType (..))
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Monitoring.Prometheus.Servant
import Kernel.Utils.Servant.HeaderAuth
import Servant hiding (throwError)
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Role as QRole
import qualified Tools.Auth.Common as Common
import qualified Tools.Auth.FleetScope as FleetScope
import qualified Tools.Auth.Verify as Verify
import Tools.Error
import Tools.Servant.HeaderAuth

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (DashboardAuth r :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (DashboardAuthS2S r :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

-- | Performs token verification with checking api access level.
type DashboardAuth at = HeaderAuthWithPayload "token" VerifyDashboard (DashboardPayload at)

-- | S2S sibling of 'DashboardAuth': also accepts a static x-api-key (resolved to a MERCHANT_SERVER
-- service account), else falls back to the usual operator session. Same 'TokenInfo' result.
type DashboardAuthS2S at = HeaderAuthS2SWithPayload VerifyDashboardS2S (DashboardPayload at)

data VerifyDashboard

data DashboardPayload (at :: DRole.DashboardAccessType)

-- | Identity only. Any merchant/city the caller operates on arrives with the
-- request (body/param for the legacy management endpoints) and is authorized
-- against the person's merchant_access there, not carried here. @token@ is the
-- session's current token (it may have replaced the one the request presented),
-- so a handler (e.g. logout) can act on just this session when a person holds
-- several concurrent tokens.
data TokenInfo = TokenInfo
  { personId :: Id DP.Person,
    token :: RegToken
  }

instance VerificationMethod VerifyDashboard where
  type VerificationResult VerifyDashboard = TokenInfo
  verificationDescription =
    "Checks whether token is registered and checks person dashboard access. \
    \If you don't have a token, use registration endpoints."

instance VerificationMethodWithPayload VerifyDashboard where
  type VerificationPayloadType VerifyDashboard = DRole.DashboardAccessType

verifyDashboardAction ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  VerificationActionWithPayload VerifyDashboard m
verifyDashboardAction = VerificationActionWithPayload verifyDashboard

verifyDashboard ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DRole.DashboardAccessType ->
  [Text] ->
  RegToken ->
  m TokenInfo
verifyDashboard requiredAccessType _pathSegments token = do
  logInfo "[Auth.verifyDashboard] START - Servant parsed request, beginning auth"
  session <- Common.verifyPerson Common.MayRotate token
  logInfo "[Auth.verifyDashboard] verifyPerson done"
  -- Fleet scope: a session an OTP opened is refused once its holder holds a role an OTP may not open. The
  -- token names no merchant, so every merchant the person can reach is checked.
  FleetScope.assertOtpSessionStillAllowedByIds session.token session.personId Nothing
  void $ verifyDashboardAccess requiredAccessType session.personId
  pure TokenInfo {personId = session.personId, token = session.token}

instance VerificationMethod VerifyDashboardS2S where
  type VerificationResult VerifyDashboardS2S = TokenInfo
  verificationDescription =
    "Verifies a dashboard S2S static api-key (or an operator session) and dashboard access."

instance VerificationMethodWithPayload VerifyDashboardS2S where
  type VerificationPayloadType VerifyDashboardS2S = DRole.DashboardAccessType

-- | An x-api-key takes the static-key path (resolved to a MERCHANT_SERVER service account); else a
-- token is the usual operator session. The handler still enforces its own capability/scope.
verifyDashboardS2S ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DRole.DashboardAccessType ->
  [Text] ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m TokenInfo
verifyDashboardS2S requiredAccessType pathSegments mbApiKey mbToken mbXff =
  case mbApiKey of
    Just apiKey -> do
      -- A key authenticates as a MERCHANT_SERVER service account, so it may only be accepted on a
      -- DASHBOARD_USER-tier S2S route; a higher tier (admin/fleet) must never be satisfied by a key.
      unless (requiredAccessType == DRole.DASHBOARD_USER) $ throwError S2SRequestRejected
      -- resolveS2SKeyPerson runs the key/client checks, the credential gates and the MERCHANT_SERVER
      -- assertion (shared with verifyDashboardS2SUser), returning the service-account person.
      person <- Verify.resolveS2SKeyPerson apiKey mbXff
      pure TokenInfo {personId = person.id, token = ""}
    Nothing -> case mbToken of
      Just token -> verifyDashboard requiredAccessType pathSegments token
      Nothing -> throwError $ InvalidToken "missing token / x-api-key"

data VerifyDashboardS2S

instance
  forall (at :: DRole.DashboardAccessType).
  SingI at =>
  (VerificationPayload DRole.DashboardAccessType) (DashboardPayload at)
  where
  toPayloadType _ = fromSing (sing @at)

verifyDashboardAccess ::
  ( BeamFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DRole.DashboardAccessType ->
  Id DP.Person ->
  m (Id DP.Person)
verifyDashboardAccess requiredAccessType personId = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Unconditional: an admin-assigned password must not authorize anything at any tier.
  Common.checkForcedPasswordChange person
  when (requiredAccessType `elem` [DRole.DASHBOARD_ADMIN, DRole.DASHBOARD_USER]) $ do
    Common.checkPasswordExpiry person
  case requiredAccessType of
    DRole.DASHBOARD_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.DASHBOARD_ADMIN
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.FLEET_OWNER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.FLEET_OWNER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.RENTAL_FLEET_OWNER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.RENTAL_FLEET_OWNER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.DASHBOARD_RELEASE_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.DASHBOARD_RELEASE_ADMIN
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.MERCHANT_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_ADMIN
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.MERCHANT_MAKER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_MAKER || role.dashboardAccessType == DRole.MERCHANT_ADMIN
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.MERCHANT_SERVER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_SERVER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.DASHBOARD_OPERATOR -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.DASHBOARD_OPERATOR
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.TICKET_DASHBOARD_USER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.TICKET_DASHBOARD_MERCHANT -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.TICKET_DASHBOARD_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.TICKET_DASHBOARD_APPROVER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError $ RoleNotPermitted (show requiredAccessType)
    DRole.DASHBOARD_USER ->
      pure person.id
