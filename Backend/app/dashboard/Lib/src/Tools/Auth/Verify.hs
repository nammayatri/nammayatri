-- | The app-independent half of dashboard API auth: resolve a session token to
-- a person, check their capability for an endpoint, and confirm merchant/city
-- scope. Everything here is keyed by an endpoint id 'Text' rather than by
-- 'UserActionType', which is what lets the application servers link this
-- without depending on the dashboard's API types.
--
-- 'Tools.Auth.ApiAuth' is the Servant-facing wrapper that computes the endpoint
-- id and adds the action type back on.
module Tools.Auth.Verify
  ( VerifiedUser (..),
    verifyDashboardUser,
    verifyPersonCredentials,
    verifyAccessLevel,
    verifyServerWithPair,
    verifyServer,
    verifyCity,
  )
where

import qualified Domain.Types.Capability as DC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPair as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Role as DRole
import qualified Domain.Types.ServerName as DSN
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.City as City
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant (parseUrlPiece)
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QM
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.MerchantPair as QMerchantPair
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Auth.Capability as Capability
import qualified Tools.Auth.Common as Common
import qualified Tools.Auth.FleetScope as FleetScope

-- | What the auth path establishes about the caller, minus anything that names
-- the dashboard's API action types.
data VerifiedUser = VerifiedUser
  { personId :: Id DP.Person,
    merchant :: DM.Merchant,
    city :: City.City,
    person :: DP.Person,
    -- | The cities and fleets the caller's active assignments hold. Empty unless the merchant has
    -- scoped assignments switched on.
    scope :: FleetScope.AuthorizedScope,
    -- | The fleets this session has chosen to work on, empty meaning all the person holds.
    fleetSelection :: [Text]
  }

verifyDashboardUser ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DSN.ServerName ->
  Text ->
  -- | Request path segments. Layer C reads the scoped endpoint's resource id
  -- from a @{param}@ capture.
  [Text] ->
  RegToken ->
  m VerifiedUser
verifyDashboardUser requiredServerAccess endpointId pathSegments token = do
  personId <- Common.verifyPerson token
  person <- verifyPersonCredentials personId
  -- One token per person: the token is identity-only, so the merchant and city
  -- being acted on come from the URL, not the token. resolveScopeFromUrl reads
  -- them from the fixed @direct-dashboard/{merchant}/{city}@ positions and
  -- validates that the merchant serves this platform and supports the city.
  -- Whether the person may act on that merchant/city is the handler-entry gate
  -- 'Tools.Auth.Scope.enforceMerchantCityAccess' (with SUPER_ADMIN bypass); Layer
  -- C below keys off the same URL merchant/city.
  urlVerified <- resolveScopeFromUrl requiredServerAccess personId person pathSegments
  -- Fleet scope: the session's own state, read from its row (an ended session has none). A session a
  -- phone OTP opened is refused once its holder holds a role an OTP may not open on this merchant.
  session <- FleetScope.sessionState token
  FleetScope.assertOtpSessionStillAllowed session urlVerified.merchant person
  let verified = urlVerified {fleetSelection = session.fleetSelection}
  ownAccess <- Capability.resolveAccess verified.person.id verified.person.roleId
  endpoints <- Capability.endpointCapabilities endpointId
  access <- FleetScope.withAssignedRoleAccess verified.merchant verified.city verified.person endpoints ownAccess
  Capability.enforce access endpoints verified.person endpointId -- Layer A -- may this operator call this endpoint at all
  Capability.enforceResourceScopeFromRequest -- Layer C -- and may they touch the specific resource named in the path
    access
    endpoints
    verified.person
    endpointId
    verified.merchant.id
    verified.city
    pathSegments
  scope <- FleetScope.resolveFleetScope verified.merchant verified.city verified.person endpointId endpoints access verified.fleetSelection
  limit <-
    if ownAccess.adminTier == DC.superAdminTier || FleetScope.allowsEndpoint ownAccess endpoints
      then pure Nothing
      else Just <$> FleetScope.addedRoleCities verified.merchant verified.person endpoints
  pure verified {scope = scope {FleetScope.limitedToCities = limit}}

-- | Resolve the merchant and city a direct-dashboard request acts on from its
-- URL. Every route reaching here is mounted as
-- @direct-dashboard\/{merchantShortId}\/{city}\/…@ (API.DirectDashboard in
-- rider-app and driver-app), parsed here exactly as the handler's Capture parses
-- it, so Layer C (resource scope), the audit trail and the DashboardUser all
-- reflect the MOC actually being addressed.
--
-- This validates only that the merchant exists, serves this platform, and
-- supports the city -- it does NOT check the person's access. That gate is
-- 'Tools.Auth.Scope.enforceMerchantCityAccess' at handler entry (which has the
-- SUPER_ADMIN bypass); a caller without access reaches the handler's first
-- statement and is denied there, before any domain action runs.
resolveScopeFromUrl ::
  BeamFlow m r =>
  DSN.ServerName ->
  Id DP.Person ->
  DP.Person ->
  [Text] ->
  m VerifiedUser
resolveScopeFromUrl requiredServerAccess personId person pathSegments =
  case pathSegments of
    ("direct-dashboard" : merchantSeg : citySeg : _)
      | Right urlCity <- parseUrlPiece citySeg -> do
        merchant <- QM.findByShortId (ShortId merchantSeg) >>= fromMaybeM AccessDenied
        unless (requiredServerAccess `elem` merchant.serverNames) $ throwError AccessDenied
        verifyCity merchant urlCity
        pure VerifiedUser {personId, merchant, city = urlCity, person, scope = FleetScope.noScope, fleetSelection = []}
    -- DashboardUserAuth is only ever mounted under direct-dashboard/{m}/{city};
    -- anything else cannot name a merchant/city to authorize against.
    _ -> throwError AccessDenied

-- | Single-login across platforms (dashboard unification): a token is bound
-- to ONE merchant row, but BAP and BPP merchants are separate rows (e.g.
-- NAMMA_YATRI vs NAMMA_YATRI_PARTNER). When the token's merchant cannot serve
-- the required platform, resolve its logical partner via merchant_pair and
-- authorize against that instead — requiring the person to hold
-- merchant_access on the partner for the same city. With no pair row (the
-- pre-merge schemas, or unpaired merchants) this reduces to exactly the
-- legacy verifyServer behavior: AccessDenied.
verifyServerWithPair ::
  BeamFlow m r =>
  DSN.ServerName ->
  Id DP.Person ->
  Id DM.Merchant ->
  City.City ->
  m DM.Merchant
verifyServerWithPair requiredServerAccess personId merchantId city = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  if requiredServerAccess `elem` merchant.serverNames
    then return merchant
    else do
      mbPair <- QMerchantPair.findByMerchantId merchantId
      partnerId <- case mbPair of
        Nothing -> throwError AccessDenied
        Just pair -> do
          let partner
                | (getId <$> pair.bapMerchantId) == Just merchantId.getId = pair.bppMerchantId
                | otherwise = pair.bapMerchantId
          maybe (throwError AccessDenied) pure partner
      partnerMerchant <- QM.findById partnerId >>= fromMaybeM (MerchantNotFound partnerId.getId)
      unless (requiredServerAccess `elem` partnerMerchant.serverNames) $ throwError AccessDenied
      -- The person must be provisioned on the partner side too; token city
      -- scope carries over 1:1.
      void $ QAccess.findByPersonIdAndMerchantIdAndCity personId partnerMerchant.id city >>= fromMaybeM AccessDenied
      return partnerMerchant

verifyServer ::
  BeamFlow m r =>
  DSN.ServerName ->
  Id DM.Merchant ->
  m DM.Merchant
verifyServer requiredServerAccess merchantId = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (requiredServerAccess `elem` merchant.serverNames) $ throwError AccessDenied
  return merchant

verifyCity :: MonadFlow m => DM.Merchant -> City.City -> m ()
verifyCity merchant city = unless (city `elem` merchant.supportedOperatingCities) $ throwError AccessDenied

-- Authorization is capability-only. The access_matrix is not consulted here
-- any more: `Tools.Auth.Capability.enforce` is the entire verdict, and an
-- endpoint with no capability behind it is denied rather than waved through.
-- `0017-capability-backfill.sql` is the data migration that makes the
-- capability set a superset of the old matrix, and must have run before this
-- code is deployed.
verifyAccessLevel ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  Text ->
  Id DP.Person ->
  m DP.Person
verifyAccessLevel endpointId personId = do
  person <- verifyPersonCredentials personId
  -- Layer A only. This is a handler-level RBAC check with no request in scope,
  -- so there is no path to read a resource id from; Layer C is enforced on the
  -- servant auth path in 'verifyDashboardUser'.
  access <- Capability.resolveAccess person.id person.roleId
  endpoints <- Capability.endpointCapabilities endpointId
  Capability.enforce access endpoints person endpointId
  pure person

-- | The password/enablement checks that gate any session, independent of which
-- endpoint is being called.
verifyPersonCredentials ::
  ( BeamFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  Id DP.Person ->
  m DP.Person
verifyPersonCredentials personId = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Unconditional: an admin-assigned password must not authorize anything at any tier.
  Common.checkForcedPasswordChange person
  maybe (pure ()) (\a -> when (a `elem` [DRole.DASHBOARD_ADMIN, DRole.DASHBOARD_USER]) $ Common.checkPasswordExpiry person) person.dashboardAccessType
  pure person
