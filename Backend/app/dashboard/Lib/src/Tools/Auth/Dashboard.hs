{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.Dashboard (DashboardAuth, VerifyDashboard, verifyDashboardAction, TokenInfo (..), module Reexport) where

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
import Tools.Error
import Tools.Servant.HeaderAuth

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (DashboardAuth r :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

-- | Performs token verification with checking api access level.
type DashboardAuth at = HeaderAuthWithPayload "token" VerifyDashboard (DashboardPayload at)

data VerifyDashboard

data DashboardPayload (at :: DRole.DashboardAccessType)

-- | Identity only. Any merchant/city the caller operates on arrives with the
-- request (body/param for the legacy management endpoints) and is authorized
-- against the person's merchant_access there, not carried here. @token@ is the
-- raw token this request authenticated with, so a handler (e.g. logout) can act
-- on just this session when a person holds several concurrent tokens.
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
  personId <- Common.verifyPerson token
  logInfo "[Auth.verifyDashboard] verifyPerson done"
  -- Fleet scope: a session an OTP opened is refused once its holder holds a role an OTP may not open. The
  -- token names no merchant, so every merchant the person can reach is checked.
  FleetScope.assertOtpSessionStillAllowedByIds token personId Nothing
  void $ verifyDashboardAccess requiredAccessType personId
  pure TokenInfo {personId, token}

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
        else throwError AccessDenied
    DRole.FLEET_OWNER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.FLEET_OWNER
        then pure person.id
        else throwError AccessDenied
    DRole.RENTAL_FLEET_OWNER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.RENTAL_FLEET_OWNER
        then pure person.id
        else throwError AccessDenied
    DRole.DASHBOARD_RELEASE_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.DASHBOARD_RELEASE_ADMIN
        then pure person.id
        else throwError AccessDenied
    DRole.MERCHANT_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_ADMIN
        then pure person.id
        else throwError AccessDenied
    DRole.MERCHANT_MAKER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_MAKER || role.dashboardAccessType == DRole.MERCHANT_ADMIN
        then pure person.id
        else throwError AccessDenied
    DRole.MERCHANT_SERVER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.MERCHANT_SERVER
        then pure person.id
        else throwError AccessDenied
    DRole.DASHBOARD_OPERATOR -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.DASHBOARD_OPERATOR
        then pure person.id
        else throwError AccessDenied
    DRole.TICKET_DASHBOARD_USER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError AccessDenied
    DRole.TICKET_DASHBOARD_MERCHANT -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError AccessDenied
    DRole.TICKET_DASHBOARD_ADMIN -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError AccessDenied
    DRole.TICKET_DASHBOARD_APPROVER -> do
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleNotFound person.roleId.getId)
      if role.dashboardAccessType == DRole.TICKET_DASHBOARD_USER
        then pure person.id
        else throwError AccessDenied
    DRole.DASHBOARD_USER ->
      pure person.id
