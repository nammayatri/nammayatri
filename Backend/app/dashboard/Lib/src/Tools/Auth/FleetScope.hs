{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.FleetScope
  ( AuthorizedScope (..),
    noScope,
    resolveFleetScope,
    CallerHoldings,
    loadCallerHoldings,
    assertOtpSessionStillAllowedWith,
    SessionState (..),
    sessionState,
    sessionStateFor,
    withAssignedRoleAccess,
    wideRoleIdsHere,
    addedRoleCities,
    allowsEndpoint,
    selectFleets,
    enforcedAssignmentRoles,
    mayOpenByOtp,
    markOtpSession,
    isRefusedOtpSession,
    assertOtpSessionStillAllowed,
    assertOtpSessionStillAllowedByIds,
    enforcedAssignmentHoldersOf,
    rolesHeldBy,
    requestedCities,
    endSessionsOnTwoFaRoleGrant,
    reachesEnforcedMerchant,
    toggleFleetSelection,
  )
where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantAccess as DAccessFields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.RegistrationToken as DReg
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.City as City
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant (FromHttpApiData (parseUrlPiece))
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Auth as CQAuth
import Storage.CachedQueries.AuthKeys (AuthVersions, authVersions)
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.PersonRoleAssignment as QPRA
import qualified Storage.Queries.RegistrationToken as QR
import qualified Storage.Queries.Role as QRole
import qualified Tools.Auth.Capability as Capability
import qualified Tools.Auth.Common as Common
import qualified Tools.Auth.Scope as DashboardScope
import Tools.Error (MerchantError (UserDisabled))

-- | What a request may touch, from the caller's active assignments: the cities and the fleets.
data AuthorizedScope = AuthorizedScope
  { cityIds :: [City.City],
    fleetIds :: [Text],
    -- | The caller reaches this endpoint only through their fleet assignments, so what it returns is
    -- limited to 'fleetIds'. False when a city or merchant assignment also grants the endpoint (that role
    -- covers everything in its scope, fleets included), and for callers left out of the check.
    fleetBound :: Bool,
    -- | Set when only a role held beside the person's own allows this call: the cities of this merchant that
    -- such a role covers. A request that names cities, or another merchant, is held to these
    -- ('addedRoleCities').
    limitedToCities :: Maybe [City.City]
  }
  deriving (Show, Eq)

noScope :: AuthorizedScope
noScope = AuthorizedScope {cityIds = [], fleetIds = [], fleetBound = False, limitedToCities = Nothing}

-- | Works out from the caller's active assignments whether they may call the endpoint, and which
-- cities and fleets they hold.
--
-- With the merchant switched OFF this does nothing. In SHADOW the answer is compared with the old
-- one, which allowed the call or the request would not have got this far, and a difference is only
-- logged. In ENFORCE the answer from assignments is the one that applies.
--
-- It also says whether the caller is fleet bound ('fleetBound'): the endpoint reaches them only through
-- their fleet assignments, none of their city or merchant assignments grants it. This depends on where the
-- assignment that grants the endpoint sits, never on the role's name or type, so custom roles are treated by
-- the scope they are held at. A capability granted to the person directly is not tied to any scope, so it counts
-- for every assignment they hold.
--
-- Two kinds of caller are left out. A super admin bypasses the capability check altogether. An
-- operator's fleet access is read from the operator association and never becomes an assignment.
resolveFleetScope ::
  BeamFlow m r =>
  DM.Merchant ->
  City.City ->
  DP.Person ->
  Text ->
  [DC.CapabilityEndpoint] ->
  Capability.CachedAccess ->
  -- | What the request read about the caller ('loadCallerHoldings').
  Maybe CallerHoldings ->
  -- | The fleets this session has chosen ('fleetSelection').
  [Text] ->
  m AuthorizedScope
resolveFleetScope merchant city person endpointId endpoints access mbHoldings selection =
  case (merchant.fleetScopeMode, mbHoldings) of
    (DFSM.OFF, _) -> pure noScope
    -- Nothing was read: a super admin, who is left out.
    (_, Nothing) -> pure noScope
    (mode, Just holdings)
      | access.adminTier == DC.superAdminTier || isOperatorRole holdings.ownRole -> pure noScope
      | otherwise -> do
        let assignments = activeHere merchant holdings
        when (null assignments) $
          logTagWarning "FLEET_SCOPE_NO_ASSIGNMENT" $
            "personId: " <> person.id.getId <> ", endpointId: " <> endpointId
        let here = filter (appliesHere merchant city) assignments
            grantingRoles = filter (roleGrants holdings endpoints) (nub (map (.roleId) here))
            grantedHere = filter ((`elem` grantingRoles) . (.roleId)) here
            viaWide = any ((/= DPRA.FLEET) . (.scopeType)) grantedHere
            viaFleet = any ((== DPRA.FLEET) . (.scopeType)) grantedHere
            allowed = viaWide || viaFleet
        unless allowed $ do
          let detail = "personId: " <> person.id.getId <> ", endpointId: " <> endpointId <> ", city: " <> show city
          case mode of
            DFSM.ENFORCE -> do
              logTagError "FLEET_SCOPE_DENIED" detail
              throwError FleetOutOfScope
            _ -> logTagError "FLEET_SCOPE_SHADOW_DIFF" $ "the old check allowed this call and the assignments do not. " <> detail
        -- Reached only through fleets: the scope is the fleets whose role grants this endpoint, not every fleet held,
        -- so a member role on one fleet does not carry an owner's endpoint there. A city or merchant role covers all
        -- the fleets inside it, so a wide grant keeps every assignment.
        let bound = viaFleet && not viaWide
        pure $ narrowTo selection (scopeOf bound (if bound then grantedHere else assignments))

-- | What the fleet scope checks of one request read about the caller, read once ('loadCallerHoldings') and shared
-- by them all, so that no table is read twice for the same request. Nothing here is cached across requests: a role
-- revoked, a fleet handed over or a session ended still counts on the very next request.
data CallerHoldings = CallerHoldings
  { ownRole :: Maybe DRole.Role,
    -- | The person's active assignments, on every merchant.
    activeAssignments :: [DPRA.PersonRoleAssignment],
    -- | What each role the person holds on this merchant allows, with their own grants and denials applied.
    capabilitiesByRole :: Map.Map (Id DRole.Role) (Set.Set Text)
  }

-- | Read, once for the request, what its fleet scope checks need, and only that. A merchant with fleet scope OFF
-- needs nothing. A super admin needs nothing, unless the session was opened by OTP. An operator is left out of the
-- fleet check, so needs their role alone, unless their own role does not allow the call in ENFORCE: then a city or
-- merchant role they hold may add it ('withAssignedRoleAccess'). Everyone else needs their role, their assignments
-- and what the roles held here allow; the assignments are read for every merchant at once, because the OTP check
-- looks past this one.
loadCallerHoldings :: BeamFlow m r => AuthVersions -> DM.Merchant -> DP.Person -> [DC.CapabilityEndpoint] -> Capability.CachedAccess -> SessionState -> m (Maybe CallerHoldings)
loadCallerHoldings versions merchant person endpoints access session
  | merchant.fleetScopeMode == DFSM.OFF = pure Nothing
  | superAdmin && not session.openedByOtp = pure Nothing
  | otherwise = do
    ownRole <- CQAuth.findRoleById versions person.roleId
    let fleetChecks = not superAdmin && not (isOperatorRole ownRole)
        -- What 'withAssignedRoleAccess' and 'addedRoleCities' need, for any caller but a super admin.
        addedRoles = merchant.fleetScopeMode == DFSM.ENFORCE && not superAdmin && not (allowsEndpoint access endpoints)
        needCapabilities = fleetChecks || addedRoles
    if not (needCapabilities || session.openedByOtp)
      then pure $ Just CallerHoldings {ownRole, activeAssignments = [], capabilitiesByRole = Map.empty}
      else do
        assignments <- filter ((== DPRA.ACTIVE) . (.status)) <$> CQAuth.findAllAssignmentsByPersonId versions person.id
        let roleIdsHere = nub [a.roleId | a <- assignments, a.merchantId == merchant.id]
        capabilitiesByRole <-
          if not needCapabilities || null roleIdsHere
            then pure Map.empty
            else Map.fromList <$> Capability.assignedRoleCapabilities versions person.id roleIdsHere
        pure $ Just CallerHoldings {ownRole, activeAssignments = assignments, capabilitiesByRole}
  where
    superAdmin = access.adminTier == DC.superAdminTier

-- | The active assignments on this merchant.
activeHere :: DM.Merchant -> CallerHoldings -> [DPRA.PersonRoleAssignment]
activeHere merchant holdings = filter ((== merchant.id) . (.merchantId)) holdings.activeAssignments

isOperatorRole :: Maybe DRole.Role -> Bool
isOperatorRole = (== Just DRole.DASHBOARD_OPERATOR) . fmap (.dashboardAccessType)

-- | Whether a role held here allows one of the endpoint's capabilities.
roleGrants :: CallerHoldings -> [DC.CapabilityEndpoint] -> Id DRole.Role -> Bool
roleGrants holdings endpoints roleId =
  any ((`Set.member` Map.findWithDefault Set.empty roleId holdings.capabilitiesByRole) . (.capabilityId.getId)) endpoints

-- | In ENFORCE, the city and merchant roles a person holds beside their own add to what they may call,
-- inside that city or merchant. A role held on a fleet adds nothing here: some APIs do not narrow what they
-- return or change by fleet, so letting such a role add them would reach past the fleet. The assignments are
-- read only when the person's own role does not already allow the call.
withAssignedRoleAccess ::
  DM.Merchant ->
  City.City ->
  DP.Person ->
  [DC.CapabilityEndpoint] ->
  Maybe CallerHoldings ->
  Capability.CachedAccess ->
  Capability.CachedAccess
withAssignedRoleAccess merchant city person endpoints mbHoldings access
  | merchant.fleetScopeMode /= DFSM.ENFORCE || access.adminTier == DC.superAdminTier || allowsEndpoint access endpoints = access
  | otherwise = case mbHoldings of
    Nothing -> access
    Just holdings ->
      case filter (/= person.roleId) (wideRoleIdsHere merchant city (activeHere merchant holdings)) of
        [] -> access
        -- What several roles allow together is what each allows, joined: grants and denials apply to each alike.
        addedRoleIds ->
          Capability.CachedAccess
            { Capability.adminTier = access.adminTier,
              Capability.capabilities = nub (access.capabilities <> concatMap (\roleId -> Set.toList (Map.findWithDefault Set.empty roleId holdings.capabilitiesByRole)) addedRoleIds)
            }

-- | For a call only the added roles allow: the cities they allow it in. A role held on the merchant covers
-- every city the merchant operates in.
addedRoleCities :: DM.Merchant -> DP.Person -> [DC.CapabilityEndpoint] -> Maybe CallerHoldings -> [City.City]
addedRoleCities merchant person endpoints mbHoldings =
  case mbHoldings of
    Nothing -> []
    Just holdings ->
      let added = [a | a <- activeHere merchant holdings, a.scopeType /= DPRA.FLEET, a.roleId /= person.roleId]
          granting = filter (roleGrants holdings endpoints . (.roleId)) added
       in if any ((== DPRA.MERCHANT) . (.scopeType)) granting
            then merchant.supportedOperatingCities
            else nub $ mapMaybe (\a -> readMaybe (T.unpack a.scopeId)) granting

-- | Whether the person's own role, with their own grants and denials, allows the call.
allowsEndpoint :: Capability.CachedAccess -> [DC.CapabilityEndpoint] -> Bool
allowsEndpoint access = any ((`elem` access.capabilities) . (.capabilityId.getId))

-- | The roles held on this city or on the merchant, which cover everything inside it.
wideRoleIdsHere :: DM.Merchant -> City.City -> [DPRA.PersonRoleAssignment] -> [Id DRole.Role]
wideRoleIdsHere merchant city assignments =
  nub [a.roleId | a <- assignments, a.scopeType /= DPRA.FLEET, appliesHere merchant city a]

-- | A fleet assignment applies wherever the request is routed, because for a fleet the city only
-- routes. A city assignment applies to its own city, and a merchant assignment to its merchant.
appliesHere :: DM.Merchant -> City.City -> DPRA.PersonRoleAssignment -> Bool
appliesHere merchant city assignment = case assignment.scopeType of
  DPRA.FLEET -> True
  DPRA.CITY -> assignment.scopeId == show city
  DPRA.MERCHANT -> assignment.scopeId == merchant.id.getId

-- | What both application servers need to know about a session, kept on its row in the dashboard
-- database: they share that database, and need not share a Redis.
data SessionState = SessionState
  { openedByOtp :: Bool,
    -- | The fleets this session has chosen to work on, when it has chosen: none chosen means all of the
    -- person's fleets. The choice belongs to the session (its token), not to the person, so a second
    -- open session is not affected by it.
    fleetSelection :: [Text]
  }

sessionStateOf :: DReg.RegistrationToken -> SessionState
sessionStateOf session = SessionState {openedByOtp = session.isOtpSession, fleetSelection = fromMaybe [] session.selectedFleetIds}

-- | The state of a session that is still open. Its row is the record of that: ending a session deletes the
-- row, and disabling it marks the row. A server can still hold the token in its own cache, and need not
-- share a Redis with the server that ended it, so every path that accepts a session reads the row here.
sessionState :: BeamFlow m r => RegToken -> m SessionState
sessionState token = do
  session <- QR.findByToken token >>= fromMaybeM (InvalidToken token)
  unless session.enabled $ throwError UserDisabled
  pure $ sessionStateOf session

-- | 'sessionState' for a request on a merchant, by the person the token was verified to be. With fleet scope OFF
-- nothing reads the session's selection or OTP mark, so the row is not read: an open session with no selection, as
-- before fleet scope. Otherwise the row comes from the fleet scope cache, in the Redis both servers share: ending,
-- disabling or changing a session retires its entry as it writes the row ('Storage.CachedQueries.AuthKeys'),
-- so an ended session is refused on the next request, on either server.
sessionStateFor :: BeamFlow m r => DM.Merchant -> AuthVersions -> Id DP.Person -> RegToken -> m SessionState
sessionStateFor merchant versions personId token
  | merchant.fleetScopeMode == DFSM.OFF = pure SessionState {openedByOtp = False, fleetSelection = []}
  | otherwise = cachedSessionState versions personId token

-- | 'sessionState' from the auth cache, by the person the token was verified to be: what a request reads on its way
-- through authorization. Ending, disabling or changing a session retires the cached row as it writes it.
cachedSessionState :: BeamFlow m r => AuthVersions -> Id DP.Person -> RegToken -> m SessionState
cachedSessionState versions personId token = do
  session <- CQAuth.findSessionByToken versions personId token >>= fromMaybeM (InvalidToken token)
  -- A token is one person's: a row of someone else is no session of theirs.
  unless (session.personId == personId) $ throwError (InvalidToken token)
  unless session.enabled $ throwError UserDisabled
  pure $ sessionStateOf session

selectFleets :: BeamFlow m r => RegToken -> [Text] -> m ()
selectFleets token fleetIds =
  QR.updateSelectedFleetIds token (if null fleetIds then Nothing else Just (nub fleetIds))

-- | The old per-fleet on/off toggles, expressed as a change to this session's selection. Enabling with
-- @onlyCurrent@ selects just those fleets, enabling adds them, disabling takes them out. Selecting
-- every fleet held clears the selection, which means the same thing. The last fleet cannot be turned off.
toggleFleetSelection :: BeamFlow m r => RegToken -> Id DP.Person -> Id DM.Merchant -> [Text] -> Bool -> Bool -> m ()
toggleFleetSelection token personId merchantId ids enable onlyCurrent = do
  assignments <- QPRA.findAllActiveByPersonIdAndMerchantId personId merchantId
  let held = nub [a.scopeId | a <- assignments, a.scopeType == DPRA.FLEET]
  unless (all (`elem` held) ids) $ throwError FleetOutOfScope
  current <- (.fleetSelection) <$> sessionState token
  let base = if null current then held else current
      next
        | enable && onlyCurrent = nub ids
        | enable = nub (base <> ids)
        | otherwise = filter (`notElem` ids) base
  when (null next) $ throwError (InvalidRequest "Select at least one fleet")
  selectFleets token (if all (`elem` next) held then [] else next)

narrowTo :: [Text] -> AuthorizedScope -> AuthorizedScope
narrowTo [] scope = scope
narrowTo selection scope = scope {fleetIds = filter (`elem` selection) scope.fleetIds}

-- | The roles a person holds through active assignments on merchants in ENFORCE
-- ('enforcedAssignmentRoleIds'), besides their own role. The login's choice of second factor reads these
-- ('Domain.Action.Dashboard.Registration.resolve2FAMode').
enforcedAssignmentRoles :: BeamFlow m r => DP.Person -> m [DRole.Role]
enforcedAssignmentRoles person = do
  assignedIds <- filter (/= person.roleId) <$> enforcedAssignmentRoleIds person.id
  QRole.findAllByIds assignedIds

-- | Role types a phone OTP was enough for before fleet scope.
fleetOtpLoginRoles :: [DRole.DashboardAccessType]
fleetOtpLoginRoles = [DRole.FLEET_OWNER, DRole.RENTAL_FLEET_OWNER, DRole.DASHBOARD_OPERATOR]

-- | A role whose second factor is an SMS code (two_fa_mode MOBILE_OTP). A phone OTP is that same proof, so
-- it may open such a role.
mobileOtpRole :: DRole.Role -> Bool
mobileOtpRole role = role.twoFaMode == DRole.MOBILE_OTP

otpOpenableRole :: DRole.Role -> Bool
otpOpenableRole role = mobileOtpRole role || role.dashboardAccessType `elem` fleetOtpLoginRoles

-- | Whether a phone OTP alone may open, or keep open, a session on this merchant. Every ENFORCE
-- assignment role must have MOBILE_OTP as its second factor, and so must the person's own role. While the
-- merchant is not in ENFORCE an own role of a fleet-side type is enough without that, as before fleet scope,
-- so fleet owners and operators do not depend on any role data being updated first.
mayOpenByOtp :: BeamFlow m r => DM.Merchant -> DP.Person -> m Bool
mayOpenByOtp merchant = mayOpenByOtpIn merchant.fleetScopeMode

mayOpenByOtpIn :: BeamFlow m r => DFSM.FleetScopeMode -> DP.Person -> m Bool
mayOpenByOtpIn mode person = do
  mbOwnRole <- QRole.findById person.roleId
  assignedIds <- enforcedAssignmentRoleIds person.id
  assignedRoles <- QRole.findAllByIds assignedIds
  let ownRoleOk
        | mode == DFSM.ENFORCE = mobileOtpRole
        | otherwise = otpOpenableRole
  pure $ maybe False ownRoleOk mbOwnRole && length assignedRoles == length assignedIds && all mobileOtpRole assignedRoles

-- | 'mayOpenByOtpIn' from the auth cache, for the check a request runs on its way through authorization: the same
-- rule, the person's own role and the roles of their active assignments on merchants in ENFORCE.
mayOpenByOtpCached :: BeamFlow m r => AuthVersions -> DFSM.FleetScopeMode -> DP.Person -> m Bool
mayOpenByOtpCached versions mode person = do
  mbOwnRole <- CQAuth.findRoleById versions person.roleId
  assignments <- filter ((== DPRA.ACTIVE) . (.status)) <$> CQAuth.findAllAssignmentsByPersonId versions person.id
  merchants <- CQAuth.findAllMerchantsByIds versions (nub (map (.merchantId) assignments))
  let enforced = [m.id | m <- merchants, m.fleetScopeMode == DFSM.ENFORCE]
      assignedIds = nub [a.roleId | a <- assignments, a.merchantId `elem` enforced]
  assignedRoles <- CQAuth.findAllRolesByIds versions assignedIds
  let ownRoleOk
        | mode == DFSM.ENFORCE = mobileOtpRole
        | otherwise = otpOpenableRole
  pure $ maybe False ownRoleOk mbOwnRole && length assignedRoles == length assignedIds && all mobileOtpRole assignedRoles

-- | A session minted by phone OTP is remembered as one, so that it can be refused later if its holder
-- comes to hold a role that needs two-factor. Without this an OTP session opened as a fleet owner would
-- carry over into a role needing two-factor granted afterwards, which is the weakest login reaching a
-- role it could never have opened. The mark is on the session's row, so it lasts exactly as long as the
-- session does, and every server sees it.
markOtpSession :: BeamFlow m r => RegToken -> m ()
markOtpSession = QR.markOtpSession

-- | An OTP-minted session whose holder may no longer keep one ('mayOpenByOtp').
isRefusedOtpSession :: BeamFlow m r => SessionState -> DM.Merchant -> DP.Person -> m Bool
isRefusedOtpSession session merchant person =
  if session.openedByOtp then not <$> mayOpenByOtp merchant person else pure False

-- | Refuse such a session. Its holder has to log in with password and TOTP.
assertOtpSessionStillAllowed :: BeamFlow m r => SessionState -> DM.Merchant -> DP.Person -> m ()
assertOtpSessionStillAllowed session merchant person = do
  refused <- isRefusedOtpSession session merchant person
  when refused $ do
    logTagError "OTP_SESSION_REFUSED" $ "personId: " <> person.id.getId
    throwError OtpSessionNotAllowed

-- | 'assertOtpSessionStillAllowed' for a request that read the caller already ('loadCallerHoldings'): the same
-- rule as 'mayOpenByOtp', reading only what is not loaded yet, the other merchants' modes and the assigned roles.
assertOtpSessionStillAllowedWith :: BeamFlow m r => AuthVersions -> Maybe CallerHoldings -> SessionState -> DM.Merchant -> DP.Person -> m ()
assertOtpSessionStillAllowedWith versions mbHoldings session merchant person =
  when session.openedByOtp $ case mbHoldings of
    Nothing -> refuseUnlessOtpAllowed person =<< mayOpenByOtpCached versions merchant.fleetScopeMode person
    Just holdings -> do
      let otherMerchantIds = nub [a.merchantId | a <- holdings.activeAssignments, a.merchantId /= merchant.id]
      others <- CQAuth.findAllMerchantsByIds versions otherMerchantIds
      let enforced = [merchant.id | merchant.fleetScopeMode == DFSM.ENFORCE] <> [m.id | m <- others, m.fleetScopeMode == DFSM.ENFORCE]
          assignedIds = nub [a.roleId | a <- holdings.activeAssignments, a.merchantId `elem` enforced]
      assignedRoles <- CQAuth.findAllRolesByIds versions assignedIds
      let ownRoleOk
            | merchant.fleetScopeMode == DFSM.ENFORCE = mobileOtpRole
            | otherwise = otpOpenableRole
          allowed = maybe False ownRoleOk holdings.ownRole && length assignedRoles == length assignedIds && all mobileOtpRole assignedRoles
      unless allowed $ do
        logTagError "OTP_SESSION_REFUSED" $ "personId: " <> person.id.getId
        throwError OtpSessionNotAllowed

-- | 'assertOtpSessionStillAllowed' for a path that has only the token. It also refuses a session that has been
-- ended ('sessionState'). The person and the merchant are read only for a session an OTP opened, and everything is
-- read from the auth cache, since every request of the login tree runs this.
--
-- One token per person: the token names no merchant. Give the merchant the request acts on when it has one;
-- with 'Nothing' the session is checked against every merchant the person has access to (merchant_access), and
-- is refused if any of them would refuse it, so the strictest of them applies. When every merchant the person
-- reaches has fleet scope OFF (or they reach none), nothing is checked, as before fleet scope.
assertOtpSessionStillAllowedByIds :: BeamFlow m r => RegToken -> Id DP.Person -> Maybe (Id DM.Merchant) -> m ()
assertOtpSessionStillAllowedByIds token personId mbMerchantId = do
  -- Every request of the login tree comes through here, in every mode: everything is read from the auth cache.
  versions <- authVersions personId
  case mbMerchantId of
    Just merchantId -> do
      merchant <- listToMaybe <$> CQAuth.findAllMerchantsByIds versions [merchantId] >>= fromMaybeM (MerchantNotFound merchantId.getId)
      session <- sessionStateFor merchant versions personId token
      when session.openedByOtp $ do
        person <- CQAuth.findPersonById versions personId >>= fromMaybeM (PersonNotFound personId.getId)
        refuseUnlessOtpAllowed person =<< mayOpenByOtpCached versions merchant.fleetScopeMode person
    Nothing -> do
      session <- cachedSessionState versions personId token
      when session.openedByOtp $ do
        merchantShortIds <- nub . map fst <$> DashboardScope.resolveMerchantAccess personId
        merchants <- catMaybes <$> mapM (CQAuth.findMerchantByShortId versions . ShortId) merchantShortIds
        -- Every merchant the person reaches has fleet scope OFF: fleet scope changes nothing for them, as before it.
        unless (all ((== DFSM.OFF) . (.fleetScopeMode)) merchants) $ do
          person <- CQAuth.findPersonById versions personId >>= fromMaybeM (PersonNotFound personId.getId)
          let mode = if any ((== DFSM.ENFORCE) . (.fleetScopeMode)) merchants then DFSM.ENFORCE else DFSM.OFF
          refuseUnlessOtpAllowed person =<< mayOpenByOtpCached versions mode person

-- | Refuse an OTP-opened session its holder may no longer keep.
refuseUnlessOtpAllowed :: BeamFlow m r => DP.Person -> Bool -> m ()
refuseUnlessOtpAllowed person allowed =
  unless allowed $ do
    logTagError "OTP_SESSION_REFUSED" $ "personId: " <> person.id.getId
    throwError OtpSessionNotAllowed

-- | The cities a list request names (a comma-separated list of names or std codes, read the way the city
-- in the URL is). Empty when it names none.
requestedCities :: Maybe Text -> [City.City]
requestedCities mbNames =
  mapMaybe (either (const Nothing) Just . parseUrlPiece) (filter (not . T.null) (maybe [] (map T.strip . T.splitOn ",") mbNames))

-- | The roles that decide how a person may log in ('heldRoleIds').
rolesHeldBy :: BeamFlow m r => DP.Person -> m [DRole.Role]
rolesHeldBy person = heldRoleIds person >>= QRole.findAllByIds

heldRoleIds :: BeamFlow m r => DP.Person -> m [Id DRole.Role]
heldRoleIds person = do
  assignedIds <- enforcedAssignmentRoleIds person.id
  pure $ nub (person.roleId : assignedIds)

-- | The roles of a person's active assignments on merchants in ENFORCE. On any other merchant an
-- assignment gives no access, so it must not change how anyone logs in. It goes by the assignment's own
-- merchant, not the one being logged in to, because a session can switch merchant without logging in again.
enforcedAssignmentRoleIds :: BeamFlow m r => Id DP.Person -> m [Id DRole.Role]
enforcedAssignmentRoleIds personId = do
  assignments <- QPRA.findAllByPersonId personId
  counted <- onEnforcedMerchants [a | a <- assignments, a.status == DPRA.ACTIVE]
  pure $ nub (map (.roleId) counted)

-- | Who holds a role through an active assignment that counts ('enforcedAssignmentRoleIds'): besides the
-- people whose own role it is, the ones a change to the role's second-factor mode reaches.
enforcedAssignmentHoldersOf :: BeamFlow m r => Id DRole.Role -> m [Id DP.Person]
enforcedAssignmentHoldersOf roleId = do
  assignments <- QPRA.findAllActiveByRoleId roleId
  counted <- onEnforcedMerchants assignments
  pure $ nub (map (.personId) counted)

onEnforcedMerchants :: BeamFlow m r => [DPRA.PersonRoleAssignment] -> m [DPRA.PersonRoleAssignment]
onEnforcedMerchants assignments = do
  merchants <- QMerchant.findAllByIds (nub (map (.merchantId) assignments))
  let enforced = [m.id | m <- merchants, m.fleetScopeMode == DFSM.ENFORCE]
  pure [a | a <- assignments, a.merchantId `elem` enforced]

-- | The ticket dashboard has an OTP login of its own, which neither checks roles nor marks the session.
ticketRoleTypes :: [DRole.DashboardAccessType]
ticketRoleTypes = [DRole.TICKET_DASHBOARD_USER, DRole.TICKET_DASHBOARD_MERCHANT, DRole.TICKET_DASHBOARD_ADMIN, DRole.TICKET_DASHBOARD_APPROVER]

isTicketRole :: DRole.Role -> Bool
isTicketRole role = role.dashboardAccessType `elem` ticketRoleTypes

-- | Called when a person is given a role that needs two-factor, with the roles they held before. Every
-- session they hold is ended when one of those may have been opened by an OTP, so none of them carries
-- over into the new role; they log in again with password and TOTP. That is the case when an OTP could
-- open all the earlier roles, whether or not a session is marked as an OTP one, and when they held a
-- ticket role, whose OTP login marks nothing. Otherwise their sessions are left alone. A new ticket
-- role, or one an OTP may open, ends nothing.
-- | Whether the person has access to a merchant whose fleet scope is ENFORCE. Only there does fleet scope change how a
-- person logs in, so a change elsewhere leaves their sessions alone, as before fleet scope.
reachesEnforcedMerchant :: BeamFlow m r => Id DP.Person -> m Bool
reachesEnforcedMerchant personId = do
  merchantIds <- nub . map (.merchantId) <$> QAccess.findAllMerchantAccessByPersonId personId
  merchants <- if null merchantIds then pure [] else QMerchant.findAllByIds merchantIds
  pure $ any ((== DFSM.ENFORCE) . (.fleetScopeMode)) merchants

endSessionsOnTwoFaRoleGrant :: (Common.AuthFlow m r, Redis.HedisFlow m r) => Id DP.Person -> [DRole.Role] -> DRole.Role -> m ()
endSessionsOnTwoFaRoleGrant personId rolesBefore newRole =
  when (needsTwoFa && mayHaveOtpSession) $ do
    Common.cleanCachedTokens personId
    QR.deleteAllByPersonId personId
  where
    needsTwoFa = not (otpOpenableRole newRole || isTicketRole newRole)
    mayHaveOtpSession = all otpOpenableRole rolesBefore || any isTicketRole rolesBefore

-- | The scope the assignments give, with whether the caller reaches the endpoint only through their fleets
-- ('fleetBound'), which the assignments alone do not say.
scopeOf :: Bool -> [DPRA.PersonRoleAssignment] -> AuthorizedScope
scopeOf bound assignments =
  AuthorizedScope
    { cityIds = nub $ mapMaybe (\a -> if a.scopeType == DPRA.CITY then readMaybe (T.unpack a.scopeId) else Nothing) assignments,
      fleetIds = nub [a.scopeId | a <- assignments, a.scopeType == DPRA.FLEET],
      fleetBound = bound,
      limitedToCities = Nothing
    }
