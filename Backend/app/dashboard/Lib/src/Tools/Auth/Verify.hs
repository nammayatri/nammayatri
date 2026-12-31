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
    verifyDashboardUserForPerson,
    verifyDashboardS2SUser,
    resolveS2SKeyPerson,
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
import qualified Domain.Types.S2sApiKey as DS2SK
import qualified Domain.Types.S2sClient as DS2SC
import qualified Domain.Types.ServerName as DSN
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.City as City
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant (parseUrlPiece)
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Auth as CQAuth
import Storage.CachedQueries.AuthKeys (AuthVersions, authVersions)
import qualified Storage.Queries.Merchant as QM
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.MerchantPair as QMerchantPair
import qualified Storage.Queries.S2sApiKey as QS2SApiKey
import qualified Storage.Queries.S2sClient as QS2SClient
import qualified Tools.Auth.Capability as Capability
import qualified Tools.Auth.Common as Common
import qualified Tools.Auth.FleetScope as FleetScope
import qualified Utils.Common.RateLimit as RL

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
    fleetSelection :: [Text],
    -- | The session's current token ('Common.VerifiedSession'). Nothing for a call with no session (an S2S api-key).
    sessionToken :: Maybe RegToken
  }

-- | The browser-facing operator session path: a @direct-dashboard@ request
-- carries its token in the @token@ header and can take a rotation back in the
-- @x-auth-token@ response header ('Tools.Auth.RotatedToken'), so rotation is
-- allowed ('Common.MayRotate').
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
verifyDashboardUser = verifyDashboardUserWith Common.MayRotate

-- | 'verifyDashboardUser' with the rotation policy chosen by the caller. The
-- S2S combinator's token fallback (an operator session token forwarded by a
-- proxy, not an S2S api-key) passes 'Common.NeverRotate': a replacement token
-- would be returned to the proxy forwarding the call, never reach the browser,
-- and so end the session once the replaced token's grace period lapsed.
verifyDashboardUserWith ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  Common.Rotation ->
  DSN.ServerName ->
  Text ->
  [Text] ->
  RegToken ->
  m VerifiedUser
verifyDashboardUserWith rotation requiredServerAccess endpointId pathSegments token = do
  session <- Common.verifyPerson rotation token
  let personId = session.personId
  -- The auth cache's versions, read once for every cached read below ('AuthVersions').
  versions <- authVersions personId
  person <- verifyPersonCredentialsWith versions personId
  authorizePerson versions requiredServerAccess endpointId pathSegments (Just session.token) person

-- | The authorization core, keyed by an already-resolved + credential-checked person so the
-- identity step (session token or S2S api-key) and its person read happen once, in the caller.
-- For a caller with no session (an S2S api-key): it has chosen no fleets and was not opened by an OTP.
verifyDashboardUserForPerson ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DSN.ServerName ->
  Text ->
  [Text] ->
  DP.Person ->
  m VerifiedUser
verifyDashboardUserForPerson requiredServerAccess endpointId pathSegments person = do
  versions <- authVersions person.id
  authorizePerson versions requiredServerAccess endpointId pathSegments Nothing person

-- | 'verifyDashboardUserForPerson' with the session token of a session login, which fleet scope reads the
-- session's state by (its fleet selection, whether a phone OTP opened it).
authorizePerson ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  AuthVersions ->
  DSN.ServerName ->
  Text ->
  [Text] ->
  Maybe RegToken ->
  DP.Person ->
  m VerifiedUser
authorizePerson versions requiredServerAccess endpointId pathSegments mbToken person = do
  let personId = person.id
  -- One token per person: the token is identity-only, so the merchant and city
  -- being acted on come from the URL, not the token. resolveScopeFromUrl reads
  -- them from the fixed @direct-dashboard/{merchant}/{city}@ positions and
  -- validates that the merchant serves this platform and supports the city.
  -- Whether the person may act on that merchant/city is the handler-entry gate
  -- 'Tools.Auth.Scope.enforceMerchantCityAccess' (with SUPER_ADMIN bypass); Layer
  -- C below keys off the same URL merchant/city.
  urlVerified <- resolveScopeFromUrl versions requiredServerAccess personId person pathSegments
  -- Fleet scope: the session's own state, read from its row (an ended session has none). A session a
  -- phone OTP opened is refused once its holder holds a role an OTP may not open on this merchant. A merchant
  -- with fleet scope OFF reads no row, as before fleet scope: ending a session there clears the token cache and
  -- deletes the row, so the next request is refused by 'Common.verifyPerson'. A call with no session (an S2S
  -- api-key) has chosen no fleets and was not opened by an OTP.
  session <- maybe (pure FleetScope.SessionState {openedByOtp = False, fleetSelection = []}) (FleetScope.sessionStateFor urlVerified.merchant versions personId) mbToken
  let verified = urlVerified {fleetSelection = session.fleetSelection, sessionToken = mbToken}
  ownAccess <- Capability.resolveAccess verified.person.id verified.person.roleId
  endpoints <- Capability.endpointCapabilities endpointId
  -- What the fleet scope checks below need about the caller, read once for all of them.
  holdings <- FleetScope.loadCallerHoldings versions verified.merchant person endpoints ownAccess session
  FleetScope.assertOtpSessionStillAllowedWith versions holdings session verified.merchant person
  let access = FleetScope.withAssignedRoleAccess verified.merchant verified.city verified.person endpoints holdings ownAccess
  Capability.enforce access endpoints verified.person endpointId -- Layer A -- may this operator call this endpoint at all
  Capability.enforceResourceScopeFromRequest -- Layer C -- and may they touch the specific resource named in the path
    versions
    access
    endpoints
    verified.person
    endpointId
    verified.merchant.id
    verified.city
    pathSegments
  scope <- FleetScope.resolveFleetScope verified.merchant verified.city verified.person endpointId endpoints access holdings verified.fleetSelection
  limit <-
    if ownAccess.adminTier == DC.superAdminTier || FleetScope.allowsEndpoint ownAccess endpoints
      then pure Nothing
      else pure . Just $ FleetScope.addedRoleCities verified.merchant verified.person endpoints holdings
  pure verified {scope = scope {FleetScope.limitedToCities = limit}}

-- | Server-to-server auth: an x-api-key takes the static-key path (hash + look up + enabled/expiry
-- + per-key IP allow-list, then the shared core as the client's MERCHANT_SERVER account); else a
-- token is the usual operator session. Lives here so both app servers share one implementation.
verifyDashboardS2SUser ::
  ( Common.AuthFlow m r,
    Redis.HedisFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DSN.ServerName ->
  Text ->
  [Text] ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m VerifiedUser
verifyDashboardS2SUser requiredServerAccess endpointId pathSegments mbApiKey mbToken mbXff =
  case mbApiKey of
    Just apiKey -> do
      person <- resolveS2SKeyPerson apiKey mbXff
      verifyDashboardUserForPerson requiredServerAccess endpointId pathSegments person
    Nothing -> case mbToken of
      -- A proxy-forwarded operator session token (reaching an s2sAccessible endpoint without an
      -- api-key) must never rotate here: the successor would be handed back to the proxy, not the
      -- browser, logging the operator out once the replaced token's grace period lapsed.
      Just token -> verifyDashboardUserWith Common.NeverRotate requiredServerAccess endpointId pathSegments token
      Nothing -> throwError $ InvalidToken "missing token / x-api-key"

-- | The S2S identity half: validate the key (hash, enabled, expiry) and its client (enabled,
-- per-key IP allow-list), run the credential gates, and assert the backing person is a
-- MERCHANT_SERVER service account. Returns the person. Shared by both S2S combinators.
resolveS2SKeyPerson ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  Text ->
  Maybe Text ->
  m DP.Person
resolveS2SKeyPerson apiKey mbXff = do
  keyHash <- getDbHash apiKey
  (s2sKey :: DS2SK.S2sApiKey) <- QS2SApiKey.findByKeyHash keyHash >>= fromMaybeM (InvalidToken "invalid api key")
  unless s2sKey.enabled $ throwError (InvalidToken "api key disabled")
  now <- getCurrentTime
  whenJust s2sKey.expiresAt $ \expiry -> when (expiry < now) $ throwError (InvalidToken "api key expired")
  (client :: DS2SC.S2sClient) <- QS2SClient.findById s2sKey.s2sClientId >>= fromMaybeM (InvalidToken "s2s client not found")
  unless client.enabled $ throwError (InvalidToken "s2s client disabled")
  -- Per-key IP allow-list; empty means no restriction (the CI case). Otherwise the
  -- x-forwarded-for client IP must match one of the stored CIDR / exact entries.
  unless (null client.allowedIps) $ do
    positionFromRight <- liftIO RL.lookupClientIpPositionFromRight
    clientIp <- (mbXff >>= RL.clientIpFromXff positionFromRight []) & fromMaybeM S2SRequestRejected
    unless (any (RL.ipMatchesEntry clientIp) client.allowedIps) $ throwError S2SRequestRejected
  person <- verifyPersonCredentials client.personId
  -- A key must authenticate only as a MERCHANT_SERVER service account, never inheriting a human/
  -- admin role if the person is later reassigned (dashboardAccessType tracks the role).
  unless (person.dashboardAccessType == Just DRole.MERCHANT_SERVER) $ throwError S2SRequestRejected
  pure person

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
  AuthVersions ->
  DSN.ServerName ->
  Id DP.Person ->
  DP.Person ->
  [Text] ->
  m VerifiedUser
resolveScopeFromUrl versions requiredServerAccess personId person pathSegments =
  case pathSegments of
    ("direct-dashboard" : merchantSeg : citySeg : _)
      | Right urlCity <- parseUrlPiece citySeg -> do
        merchant <- CQAuth.findMerchantByShortId versions (ShortId merchantSeg) >>= fromMaybeM (MerchantAccessMissing merchantSeg)
        unless (requiredServerAccess `elem` merchant.serverNames) $ throwError $ PlatformNotServed merchant.shortId.getShortId (show requiredServerAccess)
        verifyCity merchant urlCity
        pure VerifiedUser {personId, merchant, city = urlCity, person, scope = FleetScope.noScope, fleetSelection = [], sessionToken = Nothing}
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
-- legacy verifyServer behavior: PlatformNotServed.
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
        Nothing -> throwError $ PlatformNotServed merchant.shortId.getShortId (show requiredServerAccess)
        Just pair -> do
          let partner
                | (getId <$> pair.bapMerchantId) == Just merchantId.getId = pair.bppMerchantId
                | otherwise = pair.bapMerchantId
          maybe (throwError $ PlatformNotServed merchant.shortId.getShortId (show requiredServerAccess)) pure partner
      partnerMerchant <- QM.findById partnerId >>= fromMaybeM (MerchantNotFound partnerId.getId)
      unless (requiredServerAccess `elem` partnerMerchant.serverNames) $ throwError $ PlatformNotServed merchant.shortId.getShortId (show requiredServerAccess)
      -- The person must be provisioned on the partner side too; token city
      -- scope carries over 1:1.
      void $ QAccess.findByPersonIdAndMerchantIdAndCity personId partnerMerchant.id city >>= fromMaybeM (MerchantCityAccessMissing partnerMerchant.shortId.getShortId (show city))
      return partnerMerchant

verifyServer ::
  BeamFlow m r =>
  DSN.ServerName ->
  Id DM.Merchant ->
  m DM.Merchant
verifyServer requiredServerAccess merchantId = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (requiredServerAccess `elem` merchant.serverNames) $ throwError $ PlatformNotServed merchant.shortId.getShortId (show requiredServerAccess)
  return merchant

verifyCity :: MonadFlow m => DM.Merchant -> City.City -> m ()
verifyCity merchant city = unless (city `elem` merchant.supportedOperatingCities) $ throwError $ CityNotSupported merchant.shortId.getShortId (show city)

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
  versions <- authVersions personId
  verifyPersonCredentialsWith versions personId

-- | 'verifyPersonCredentials' with the auth cache's versions already read for the request.
verifyPersonCredentialsWith ::
  ( BeamFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  AuthVersions ->
  Id DP.Person ->
  m DP.Person
verifyPersonCredentialsWith versions personId = do
  -- From the auth cache, without the person's secrets ('CQAuth.findPersonById'): what is checked here reads only
  -- whether a password is set, and code that needs the secret itself reads the row.
  person <- CQAuth.findPersonById versions personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Unconditional: an admin-assigned password must not authorize anything at any tier.
  Common.checkForcedPasswordChange person
  maybe (pure ()) (\a -> when (a `elem` [DRole.DASHBOARD_ADMIN, DRole.DASHBOARD_USER]) $ Common.checkPasswordExpiry person) person.dashboardAccessType
  pure person
