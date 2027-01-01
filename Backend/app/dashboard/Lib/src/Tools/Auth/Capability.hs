{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.Capability
  ( CachedAccess (..),
    computeEffective,
    computeEffectiveForRoleGroups,
    resolveAccess,
    assignedRoleCapabilities,
    holdsCapability,
    adminTierOf,
    isSuperAdmin,
    invalidatePerson,
    invalidateEveryone,
    endpointCapabilities,
    enforce,
    enforceResourceScopeFromRequest,
  )
where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.ResourceScope as DRS
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.City as City
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Auth as CQAuth
import Storage.CachedQueries.AuthKeys (AuthVersions (..), bumpPersons)
import qualified Storage.Queries.PersonCapability as QPC
import qualified Storage.Queries.PersonTier as QPT
import qualified Storage.Queries.RoleCapability as QRC
import Tools.Error (ResourceScopeError (..))

-- Capability enforcement — THE authority for dashboard API authorization.
--
-- There is no access_matrix fallback: an endpoint with no capability behind it
-- is denied, not waved through. `0017-capability-backfill.sql` is what makes
-- that safe; it grants every role the capability behind each endpoint the
-- matrix already allowed it, so the capability set is a superset of legacy
-- before this code is deployed. Its section-1 report must be empty (no matrix
-- grant lacking a capability) or those endpoints become unreachable.
--
-- SUPER_ADMIN bypasses the check entirely. That is break-glass by design
-- (PLAN.md admin tiering) — the tier is DB-seeded, never mintable over the
-- API — and every use of it logs.

-- | Everything the auth path needs about a person, cached as one value so a
-- request costs one Redis read instead of three Postgres queries.
data CachedAccess = CachedAccess
  { adminTier :: Text,
    capabilities :: [Text]
  }
  deriving (Show, Generic, FromJSON, ToJSON)

------------------------------------------------------------------- caching

-- Cache invalidation has two shapes. A person_capability change touches one
-- person, so it deletes that person's key. A role_capability change touches
-- every member of the role, and enumerating them is a scan — so instead a
-- global version counter is part of the key, and bumping it retires every
-- cached set at once. The version key outlives the entry TTL by a wide margin,
-- so a version rollback can never resurrect a live stale entry.
capabilityVersionKey :: Text
capabilityVersionKey = "dsh:caps:version"

capabilityCacheTtl :: Int
capabilityCacheTtl = 600

capabilityVersionTtl :: Int
capabilityVersionTtl = 2592000 -- 30 days

capabilityCacheKey :: Int -> Id DP.Person -> Text
capabilityCacheKey version personId =
  "dsh:caps:v" <> show version <> ":" <> personId.getId

-- | What each role the person holds through assignments allows ('assignedRoleCapabilities'), under the person's own
-- key. The role ids are sorted by the caller, so a set always gives the same key.
assignedRoleCapabilitiesKey :: Int -> Id DP.Person -> Integer -> [Id DRole.Role] -> Text
assignedRoleCapabilitiesKey version personId personVer roleIds =
  capabilityCacheKey version personId <> ":p" <> show personVer <> ":roles:" <> T.intercalate "," (map getId roleIds)

-- The cache lives in the Redis both applications share ('Redis.withCrossAppRedis'), so a change made on one server
-- retires the entries the other reads.
currentVersion :: Redis.HedisFlow m r => m Int
currentVersion = fromMaybe 0 <$> Redis.withCrossAppRedis (Redis.get capabilityVersionKey)

-- | Drop one person's cached sets — for person_capability grants and denies. Their own role's set is deleted, and
-- the sets of the roles they hold beside it ('assignedRoleCapabilities') are retired with the person's version.
invalidatePerson :: (Redis.HedisFlow m r, TryException m) => Id DP.Person -> m ()
invalidatePerson personId = do
  version <- currentVersion
  Redis.withCrossAppRedis $ Redis.del $ capabilityCacheKey version personId
  bumpPersons [personId]

-- | Retire every cached set — for role_capability changes.
invalidateEveryone :: Redis.HedisFlow m r => m ()
invalidateEveryone = do
  version <- currentVersion
  Redis.withCrossAppRedis $ Redis.setExp capabilityVersionKey (version + 1) capabilityVersionTtl

--------------------------------------------------------------- resolution

-- | Effective set = (role capabilities ∪ live GRANTs) − live DENYs.
computeEffective :: BeamFlow m r => Id DP.Person -> Id DRole.Role -> m [Text]
computeEffective personId roleId =
  computeEffectiveForRoleGroups personId [[roleId]] <&> \case
    effective : _ -> Set.toList effective
    [] -> []

-- | The effective set for each group of roles, in the order given: what the roles of a group give together,
-- plus the person's live GRANTs, minus their live DENYs. The roles' capabilities and the person's overrides are
-- each read once, however many groups there are.
computeEffectiveForRoleGroups :: BeamFlow m r => Id DP.Person -> [[Id DRole.Role]] -> m [Set.Set Text]
computeEffectiveForRoleGroups personId groups = do
  now <- getCurrentTime
  roleCaps <- QRC.findAllByRoleIds (nub (concat groups))
  overrides <- QPC.findAllByPersonId personId
  let live pc = maybe True (> now) pc.expiresAt
      grants = Set.fromList [pc.capabilityId.getId | pc <- overrides, pc.mode == DC.GRANT, live pc]
      denies = Set.fromList [pc.capabilityId.getId | pc <- overrides, pc.mode == DC.DENY, live pc]
      capsByRole = Map.fromListWith Set.union [(rc.roleId, Set.singleton rc.capabilityId.getId) | rc <- roleCaps]
      capsOf roleId = Map.findWithDefault Set.empty roleId capsByRole
  pure [(Set.unions (map capsOf group) `Set.union` grants) `Set.difference` denies | group <- groups]

adminTierOf :: BeamFlow m r => Id DP.Person -> m Text
adminTierOf personId = maybe DC.userTier (.adminTier) <$> QPT.findByPersonId personId

isSuperAdmin :: BeamFlow m r => Id DP.Person -> m Bool
isSuperAdmin personId = (== DC.superAdminTier) <$> adminTierOf personId

-- | Cached tier + effective capability set.
resolveAccess ::
  (BeamFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  Id DRole.Role ->
  m CachedAccess
resolveAccess personId roleId = do
  version <- currentVersion
  let key = capabilityCacheKey version personId
  mbCached <- Redis.withCrossAppRedis (Redis.get key)
  case mbCached of
    Just cached -> pure cached
    Nothing -> do
      tier <- adminTierOf personId
      caps <- computeEffective personId roleId
      let value = CachedAccess {adminTier = tier, capabilities = caps}
      Redis.withCrossAppRedis $ Redis.setExp key value capabilityCacheTtl
      pure value

-- | What each of these roles allows the person, one role at a time ('computeEffectiveForRoleGroups'), for the roles
-- they hold through assignments beside their own. Cached like 'resolveAccess': a role_capability change retires it
-- with the capability version, and the person's own grants and denies ('invalidatePerson') and assignment changes
-- with the person's fleet scope version ('Storage.CachedQueries.AuthKeys').
assignedRoleCapabilities :: (BeamFlow m r, Redis.HedisFlow m r) => AuthVersions -> Id DP.Person -> [Id DRole.Role] -> m [(Id DRole.Role, Set.Set Text)]
assignedRoleCapabilities _ _ [] = pure []
assignedRoleCapabilities versions personId roleIds = do
  version <- currentVersion
  let ids = sortOn getId (nub roleIds)
      compute = zip ids <$> computeEffectiveForRoleGroups personId [[roleId] | roleId <- ids]
  -- The person's version could not be read: the database answers and nothing is cached ('AuthVersions').
  case versions.personVer of
    Nothing -> compute
    Just personVer -> do
      let key = assignedRoleCapabilitiesKey version personId personVer ids
      Redis.withCrossAppRedis (Redis.safeGet key) >>= \case
        Just cached -> pure [(Id roleId, Set.fromList caps) | (roleId, caps) <- cached]
        Nothing -> do
          pairs <- compute
          let stored = [(getId roleId, Set.toList caps) | (roleId, caps) <- pairs] :: [(Text, [Text])]
          Redis.withCrossAppRedis $ Redis.setExp key stored capabilityCacheTtl
          pure pairs

-- | Whether an access set holds a capability; SUPER_ADMIN holds every capability, as in 'enforce'.
holdsCapability :: CachedAccess -> Text -> Bool
holdsCapability access capabilityId = access.adminTier == DC.superAdminTier || capabilityId `elem` access.capabilities

-------------------------------------------------------------- enforcement

-- | The capability_endpoint rows for an endpoint — which capabilities grant it
-- and each one's Layer C binding. verifyApi fetches this ONCE and shares it with
-- both the Layer A (enforce) and Layer C (enforceResourceScopeFromRequest) checks.
endpointCapabilities :: BeamFlow m r => Text -> m [DC.CapabilityEndpoint]
endpointCapabilities = CQAuth.findAllCapabilitiesByEndpointId

enforce ::
  BeamFlow m r =>
  CachedAccess ->
  [DC.CapabilityEndpoint] ->
  DP.Person ->
  Text ->
  m ()
enforce access endpoints person endpointId =
  if access.adminTier == DC.superAdminTier
    then
      logTagError "SUPER_ADMIN_BREAKGLASS" $
        "personId: " <> person.id.getId <> ", endpointId: " <> endpointId
    else do
      -- An endpoint may be assigned to several capabilities; holding ANY of
      -- them grants the call. Same ANY-of rule the frontend applies to
      -- NavItem.requires.
      let capabilityIds = map (.capabilityId.getId) endpoints
      case capabilityIds of
        -- Fail closed. An unmapped endpoint is a seeding bug, not an open
        -- door: extend the shim in generate_capability_seed.py and reseed.
        [] -> do
          logTagError "CAPABILITY_UNMAPPED_ENDPOINT" $
            "endpointId: " <> endpointId <> ", personId: " <> person.id.getId
          throwError CapabilityEndpointUnmapped
        _ ->
          unless (any (`elem` access.capabilities) capabilityIds) $ do
            logTagError "CAPABILITY_DENIED" $
              "endpointId: " <> endpointId
                <> ", capabilityIds: "
                <> T.intercalate "|" capabilityIds
                <> ", personId: "
                <> person.id.getId
                <> ", roleId: "
                <> person.roleId.getId
            throwError $ CapabilityMissing capabilityIds

------------------------------------------------- resource scope (Layer C)

-- | Path-capture read: the segment(s) immediately following @marker@ in the
-- request's path segments — e.g. marker "specialLocation" on
-- @[…,"specialLocation","sl-42","gates","upsert"]@ → @["sl-42"]@.
pathValueAfter :: Text -> [Text] -> [Text]
pathValueAfter marker segs = [nxt | (s, nxt) <- zip segs (drop 1 segs), s == marker]

-- | Core check: the request's ids for one type must be in the caller's allowlist
-- (DRS.wildcardResourceId "*" = full-MOC; empty allowlist = deny-all). 403 on the
-- first stray id.
checkResourceIds ::
  BeamFlow m r =>
  AuthVersions ->
  DP.Person ->
  Text ->
  Id DM.Merchant ->
  City.City ->
  DRS.ResourceType ->
  [Text] ->
  m ()
checkResourceIds versions person endpointId merchantId city resourceType targetIds = do
  allowed <- CQAuth.findResourceIds versions person.id merchantId city resourceType
  logDebug $ "LAYER_C checkResourceIds type=" <> show resourceType <> " city=" <> show city <> " merchantId=" <> merchantId.getId <> " allowed=" <> show allowed <> " targets=" <> show targetIds
  let allowedSet = Set.fromList allowed
  -- Scope is OPT-IN: no rows for this (person, MOC, resourceType) => the person
  -- is unrestricted for it => allow all. A person is only limited once they have
  -- explicit rows. '*' (wildcardResourceId) is the same allow-all, kept for
  -- explicitness/back-compat. Only a NON-EMPTY, non-wildcard row set restricts.
  unless (null allowed || DRS.wildcardResourceId `Set.member` allowedSet) $
    case targetIds of
      -- Reached only when the person HAS restricting rows but no id resolved from
      -- the request: almost always a binding gap (the id is in the body / under a
      -- param the convention doesn't cover — such endpoints should be marked
      -- __HANDLER__ or __SKIP__). We log LOUDLY but PASS: scoping is opt-in
      -- (allow-by-default), so passing here is consistent, and a single capability
      -- backs many endpoints (id-carrying and not). Fix by binding the endpoint
      -- (resource_id_param) or marking it __SKIP__/__HANDLER__.
      [] ->
        logTagError "RESOURCE_SCOPE_UNRESOLVED" $
          "scoped endpoint resolved zero resource ids — passing (fail-open); set capability_endpoint.resource_id_param (or __SKIP__/__HANDLER__). "
            <> "endpointId: "
            <> endpointId
            <> ", personId: "
            <> person.id.getId
            <> ", resourceType: "
            <> show resourceType
      _ ->
        case filter (`Set.notMember` allowedSet) targetIds of
          [] -> pure ()
          (stray : _) -> do
            logTagError "RESOURCE_OUT_OF_SCOPE" $
              "endpointId: " <> endpointId <> ", personId: " <> person.id.getId
                <> ", roleId: "
                <> person.roleId.getId
                <> ", merchantId: "
                <> merchantId.getId
                <> ", city: "
                <> show city
                <> ", resourceType: "
                <> show resourceType
                <> ", resourceId: "
                <> stray
            throwError (ResourceOutOfScope (show resourceType) stray)

-- | The GENERIC ops gate — run in verifyApi for every endpoint, no per-handler
-- code. Resolves the endpoint's scoping from data (capability.resource_type +
-- capability_endpoint.resource_id_param) and reads the resource id from the
-- request's path captures only ("param:<name>"). SUPER_ADMIN / unscoped-capability
-- holders pass; a "__SKIP__"/"__HANDLER__" binding short-circuits.
enforceResourceScopeFromRequest ::
  BeamFlow m r =>
  AuthVersions ->
  CachedAccess ->
  [DC.CapabilityEndpoint] ->
  DP.Person ->
  Text ->
  Id DM.Merchant ->
  City.City ->
  [Text] ->
  m ()
enforceResourceScopeFromRequest versions access endpoints person endpointId merchantId city pathSegments = do
  logDebug $ "LAYER_C enter endpointId=" <> endpointId <> " adminTier=" <> access.adminTier <> " capsCount=" <> show (length access.capabilities) <> " pathSegs=[" <> T.intercalate "," pathSegments <> "]"
  unless (access.adminTier == DC.superAdminTier) $ do
    let heldRows = filter (\ce -> ce.capabilityId.getId `elem` access.capabilities) endpoints
        binding = listToMaybe (mapMaybe (.resourceIdParam) heldRows)
    logDebug $ "LAYER_C binding=" <> show binding
    -- Nothing (no binding at all) can only ever pass — skip the capability
    -- lookups on the hot auth path. RESOURCE_SCOPE_UNRESOLVED then fires only for
    -- a genuinely-bound endpoint whose marker resolved no id (a real mis-seed),
    -- not for every unbound endpoint.
    unless (binding == Just DRS.BindSkip || binding == Just DRS.BindHandler || isNothing binding) $ do
      -- One round trip for all the held capabilities.
      heldCaps <- CQAuth.findAllCapabilitiesByIds (nub (map (.capabilityId) heldRows))
      let heldTypes = map (.resourceType) heldCaps
          mbTypes = if any isNothing heldTypes then Nothing else Just (nub (catMaybes heldTypes))
      logDebug $ "LAYER_C mbTypes=" <> show mbTypes
      forM_ mbTypes $ \types ->
        forM_ types $ \resourceType -> do
          let ids = case binding of
                Just (DRS.BindParam name) -> pathValueAfter name pathSegments
                _ -> []
          logDebug $ "LAYER_C checking type=" <> show resourceType <> " ids=" <> show ids
          checkResourceIds versions person endpointId merchantId city resourceType ids
