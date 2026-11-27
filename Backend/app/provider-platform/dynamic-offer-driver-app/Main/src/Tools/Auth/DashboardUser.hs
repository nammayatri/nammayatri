{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Verifying a dashboard operator's session inside driver-app, so dashboard
-- requests need not be proxied through provider-dashboard just to be
-- authorized.
--
-- The verification itself is lib-dashboard's; all this adds is routing those
-- queries at the dashboard database, which lives in a separate Postgres
-- database from atlas_driver_offer_bpp.
--
-- Contrast with 'Tools.Auth.DashboardTokenAuth', which only compares one shared
-- static token and cannot tell one operator from another.
module Tools.Auth.DashboardUser
  ( verifyDashboardUser,
    verifyDashboardUserS2S,
    DashboardS2SAuthFlow,
    auditDashboardAction,
    enforceMerchantCityAccessForUser,
    DashboardUser (..),
    DashboardAuthFlow,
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
    revokeDashboardSessions,
    FleetOwnerRegistration (..),
    beginFleetOwnerRegistration,
    completeFleetOwnerRegistration,
    fleetOwnerAccessType,
    fleetOwnerRoleSwitch,
    setFleetOwnerRole,
    requestorCityAccess,
    requestorHasCapability,
  )
where

import "lib-dashboard" Dashboard.Common ()
import qualified DashboardAlert.Domain.Types.Audience as Fields
import qualified Data.Text as T
import qualified "lib-dashboard" Domain.Action.Dashboard.AssignmentSync as AssignSync
import qualified "lib-dashboard" Domain.Types.Capability as DDashboardCapability
import qualified Domain.Types.FleetOwnership as DFO
import qualified "lib-dashboard" Domain.Types.FleetScopeMode as DFSM
import qualified "lib-dashboard" Domain.Types.Merchant as DDashboardMerchant
import qualified "lib-dashboard" Domain.Types.Person as DDashboardPerson
import qualified "lib-dashboard" Domain.Types.Person.Type as DDashboardPersonE (PersonE (..))
import qualified "lib-dashboard" Domain.Types.Role as DDashboardRole
import qualified "lib-dashboard" Domain.Types.ServerName as DSN
import Environment (Flow)
import qualified Environment as Fields
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Encryption (EncryptedHashed, decrypt, encrypt)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.City as City
import Kernel.Types.Error (AuthError (AccessDenied), GenericError (InvalidRequest), PersonError (PersonDoesNotExist))
import Kernel.Types.HideSecrets (HideSecrets (..))
import Kernel.Types.Id (Id (..), ShortId (..))
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions)
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import "lib-dashboard" Storage.Beam.BeamFlow (BeamFlow)
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified "lib-dashboard" Storage.Queries.AuditTransaction as QAudit
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified "lib-dashboard" Storage.Queries.Merchant as QDashboardMerchant
import qualified "lib-dashboard" Storage.Queries.MerchantAccess as QDashboardAccess
import qualified Storage.Queries.Person as QP
import qualified "lib-dashboard" Storage.Queries.Person as QDashboardPerson
import qualified "lib-dashboard" Storage.Queries.RegistrationToken as QDashboardRegistrationToken
import qualified "lib-dashboard" Storage.Queries.Role as QDashboardRole
import "lib-dashboard" Tools.Auth.ApiAuth (dashboardApiHitsCountKey)
import qualified "lib-dashboard" Tools.Auth.Capability as DashboardCapability
import qualified "lib-dashboard" Tools.Auth.Common as DashboardCommon
import qualified "lib-dashboard" Tools.Auth.FleetScope as FleetScope
import qualified "lib-dashboard" Tools.Auth.Scope as DashboardScope
import qualified "lib-dashboard" Tools.Auth.Verify as Verify
import qualified "lib-dashboard" Tools.DashboardTopic as DTopic
import qualified "lib-dashboard" Tools.Error as DashboardError
import qualified Tools.Fields as Fields

-- | What an application server needs in its environment to verify a dashboard
-- session: the dashboard token caches, the registration-token policy, and the
-- password-expiry setting. Satisfied by driver-app's AppEnv.
type DashboardAuthFlow m r =
  ( DashboardCommon.AuthFlow m r,
    Redis.HedisFlow m r,
    MonadMask m,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int],
    HasFlowEnv m r '["dashboardApiRateLimitOptions" ::: APIRateLimitOptions]
  )

-- | Who the caller is, once their session and capability have checked out.
data DashboardUser = DashboardUser
  { personId :: Id DDashboardPerson.Person,
    merchant :: DDashboardMerchant.Merchant,
    city :: City.City,
    person :: DDashboardPerson.Person,
    -- | The cities and fleets the caller's active assignments hold. Empty unless the merchant has
    -- scoped assignments switched on.
    scope :: FleetScope.AuthorizedScope,
    -- | The session this request came in on. A fleet selection belongs to the session. Nothing for a server-to-server
    -- call made with an api key: it has no session.
    sessionToken :: Maybe RegToken
  }

-- | Handler-entry merchant/city authorization. The generated handler calls this
-- first with the verified operator and its own typed merchant/city `Capture`
-- args. Polymorphic in the merchant phantom (@b@) because the application
-- server's `Merchant` type differs from lib-dashboard's; only the short-id text
-- is needed for the merchant_access match.
enforceMerchantCityAccessForUser ::
  DashboardAuthFlow m r =>
  DashboardUser ->
  ShortId b ->
  City.City ->
  m ()
enforceMerchantCityAccessForUser dashboardUser merchantSid city =
  runInDashboardDb $
    DashboardScope.enforceMerchantCityAccess dashboardUser.personId (getShortId merchantSid) city

-- | @verifyDashboardUser serverName endpointId token@ resolves the session,
-- enforces the capability registered for @endpointId@, and checks merchant and
-- city scope.
--
-- @endpointId@ is the same string the dashboard uses -- MODULE\/RESOURCE\/ACTION,
-- as stored in capability_endpoint -- which driver-app can build from the
-- generated action types it already owns, with no dependency on the dashboard's
-- API packages.
--
-- Every query inside runs against the dashboard database. The scope is kept
-- tight on purpose: anything else run inside it would resolve there too.
--
-- @pathSegments@ carries the request path so Layer C (resource scoping) can
-- read the resource id out of a @{param}@ capture. Without it a route served
-- directly here would be authorized more loosely than the same route served
-- through provider-dashboard.
-- | Shared tail of the dashboard-user wrappers: resolve inside the dashboard DB, apply the
-- per-operator rate limit (Redis, so outside the DB scope; a rejected call never reaches the
-- handler's audit write), and build the DashboardUser.
toDashboardUser :: DashboardAuthFlow m r => Maybe RegToken -> m Verify.VerifiedUser -> m DashboardUser
toDashboardUser sessionToken resolve = do
  verified <- runInDashboardDb resolve
  rateLimitOptions <- asks (.dashboardApiRateLimitOptions)
  checkSlidingWindowLimitWithOptions (dashboardApiHitsCountKey verified.personId) rateLimitOptions
  pure
    DashboardUser
      { personId = verified.personId,
        merchant = verified.merchant,
        city = verified.city,
        person = verified.person,
        scope = verified.scope,
        sessionToken
      }

verifyDashboardUser :: DashboardAuthFlow m r => DSN.ServerName -> Text -> [Text] -> RegToken -> m DashboardUser
verifyDashboardUser serverName endpointId pathSegments token =
  toDashboardUser (Just token) (Verify.verifyDashboardUser serverName endpointId pathSegments token)

-- | Server-to-server auth adds key hashing on top of 'DashboardAuthFlow'.
type DashboardS2SAuthFlow m r =
  ( DashboardAuthFlow m r,
    EncFlow m r
  )

-- | Entry point for the S2S combinator. The resolution (key or token) lives in lib-dashboard's
-- 'Verify.verifyDashboardS2SUser'; this wrapper adds the dashboard-DB scope and rate limit.
verifyDashboardUserS2S ::
  DashboardS2SAuthFlow m r =>
  DSN.ServerName ->
  Text ->
  [Text] ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m DashboardUser
verifyDashboardUserS2S serverName endpointId pathSegments mbApiKey mbToken mbXff =
  -- An api key wins over a token and the token is then not verified, so the call has a session only when it came
  -- in on a token alone ('Verify.verifyDashboardS2SUser').
  toDashboardUser (if isJust mbApiKey then Nothing else mbToken) (Verify.verifyDashboardS2SUser serverName endpointId pathSegments mbApiKey mbToken mbXff)

-- | Record a direct-dashboard action in the shared audit trail, with the request
-- body when there is one.
--
-- Called by the generated @API.Action.DashboardAuth@ handler of every non-GET
-- endpoint once Servant has decoded the body. That is why it is not part of
-- 'verifyDashboardUser': auth runs before the body is read. The body goes
-- through 'hideSecrets', exactly as provider-dashboard stores it.
auditDashboardAction ::
  (DashboardAuthFlow m r, HideSecrets req) =>
  DSN.ServerName ->
  Text ->
  DashboardUser ->
  Maybe req ->
  m ()
auditDashboardAction serverName endpointId dashboardUser mbReq =
  runInDashboardDb $
    QAudit.writeAuditTransaction
      QAudit.AuditTransaction
        { requestorId = Just dashboardUser.personId.getId,
          merchantId = Just dashboardUser.merchant.id.getId,
          serverName = Just serverName,
          endpoint = endpointId,
          commonDriverId = Nothing,
          commonRideId = Nothing,
          request = encodeToText . hideSecrets <$> mbReq,
          response = Nothing,
          responseError = Nothing
        }

-- | Is the calling operator a fleet owner?
--
-- Some endpoints take this, and the caller's own person id, as PATH captures on
-- their "Helper" variant -- the shape an internal caller uses. provider-dashboard
-- serves the public variant instead and fills both in from the session
-- (@Domain.Action.ProviderPlatform.RideBooking.Driver.getRequestorFleetFlag@).
-- Serving the route directly has to do the same, or the public URL gains two
-- segments that no client sends.
--
-- The role lives in the dashboard database, hence the scope switch.
requestorFleetFlag :: DashboardAuthFlow m r => DashboardUser -> m Bool
requestorFleetFlag dashboardUser = runInDashboardDb $ do
  role <-
    QDashboardRole.findById dashboardUser.person.roleId
      >>= fromMaybeM (DashboardError.RoleNotFound dashboardUser.person.roleId.getId)
  pure $
    role.dashboardAccessType == DDashboardRole.FLEET_OWNER
      || role.dashboardAccessType == DDashboardRole.RENTAL_FLEET_OWNER

-- | The calling operator's person id, as the text those endpoints expect.
--
-- Several endpoints take this as a PATH capture on their "Helper" variant --
-- named fleetOwnerId, requestorId, volunteerId or dashboardUserName depending on
-- the endpoint, but always the caller. provider-dashboard passes
-- @apiTokenInfo.personId.getId@ there; serving the route directly does the same.
dashboardRequestorId :: DashboardUser -> Text
dashboardRequestorId dashboardUser = dashboardUser.personId.getId

-- | The caller's merchant setting that decides how a fleet request resolves its
-- fleet owner. provider-dashboard branched on this before forwarding; see
-- 'SharedLogic.Fleet.getMbFleetOwnerAndRequestorIdMerchantBased'.
requestorHasFleetMemberHierarchy :: DashboardUser -> Maybe Bool
requestorHasFleetMemberHierarchy dashboardUser = dashboardUser.merchant.hasFleetMemberHierarchy

-- | Whether the caller's dashboard role is a fleet owner's. Read off the
-- session's person, the same way provider-dashboard's @DP.isFleetOwner@ did.
--
-- Unlike 'requestorFleetFlag' this needs no further query: the access type is
-- denormalised onto the person row.
requestorIsFleetOwner :: DashboardUser -> Bool
requestorIsFleetOwner dashboardUser = DDashboardPerson.isFleetOwner dashboardUser.person

-- | Whether the caller's dashboard role is a fleet owner's or an operator's: the roles that act on
-- fleets they own, belong to or operate. Every other role is authorised by capability instead.
requestorIsFleetSide :: DashboardUser -> Bool
requestorIsFleetSide dashboardUser =
  DDashboardPerson.isFleetOwner dashboardUser.person
    || dashboardUser.person.dashboardAccessType == Just DDashboardRole.DASHBOARD_OPERATOR

-- | Refuse an unverified fleet owner.
--
-- provider-dashboard ran this guard (@Domain.Action.ProviderPlatform.CheckVerification@)
-- before forwarding the fleet write endpoints. Where the unified onboarding recompute
-- keeps fleet_owner_information current, its verified flag decides; elsewhere the dashboard copy does.
--
-- Once a merchant enforces scoped assignments this gate steps aside: the person's @verified@ flag was
-- only ever a copy of the fleet's own, so the fleet's status is checked instead, for the fleet the
-- request is about ('SharedLogic.FleetScope.authorizeFleetIds').
checkFleetOwnerVerification :: DashboardUser -> Flow ()
checkFleetOwnerVerification dashboardUser =
  unless (dashboardUser.merchant.fleetScopeMode == DFSM.ENFORCE) $ do
    isFleetOwner <- requestorFleetFlag dashboardUser
    when isFleetOwner $ do
      let fleetOwnerId = dashboardRequestorId dashboardUser
      mbFleetOwner <- QP.findById (Id fleetOwnerId)
      mbTransporterConfig <- maybe (pure Nothing) (\fleetOwner -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = fleetOwner.merchantOperatingCityId.getId}) Nothing) mbFleetOwner
      verified <-
        if (mbTransporterConfig >>= (.unifiedOnboardingFlagsRecompute)) == Just True
          then maybe False (.verified) <$> QFOI.findByPrimaryKey (Id fleetOwnerId)
          else pure (dashboardUser.person.verified /= Just False)
      unless verified $ throwError (InvalidRequest "Fleet owner is not verified")

-- | The alert topic the calling operator subscribes to.
--
-- provider-dashboard resolved this from the session before forwarding the
-- notification routes, and passed it as a path capture the public URL does not
-- carry ('Tools.DashboardTopic.resolveTopicForPerson').
--
-- The fleet-owner ids are taken as an argument, already resolved: that lookup
-- reads the APPLICATION database while everything else here reads the
-- dashboard one, and only one scope can be active at a time.
resolveRequestorTopic :: (DashboardAuthFlow m r, BeamFlow m r) => [Text] -> DashboardUser -> m Text
resolveRequestorTopic fleetOwnerIds dashboardUser =
  runInDashboardDb $ do
    (topic, _) <- DTopic.resolveTopicForPerson (const $ pure fleetOwnerIds) dashboardUser.personId
    pure topic.getTopic

-- | Move a dashboard user to another dashboard role.
--
-- The whole of this route lived in provider-dashboard
-- (@Domain.Action.ProviderPlatform.Management.Account.putAccountUpdateRole@):
-- it reads and writes only the dashboard database and never reached an
-- application server, so serving it here means doing that work rather than
-- forwarding it. Merchant and city scope are already enforced by the
-- 'DashboardUserAuth' combinator that guards the route.
updateDashboardPersonRole :: (DashboardAuthFlow m r, BeamFlow m r) => Text -> Text -> m ()
updateDashboardPersonRole personId roleId = runInDashboardDb $ do
  person <- QDashboardPerson.findById (Id personId) >>= fromMaybeM (PersonDoesNotExist personId)
  oldRole <- QDashboardRole.findById person.roleId >>= fromMaybeM (DashboardError.RoleDoesNotExist person.roleId.getId)
  newRole <- QDashboardRole.findById (Id roleId) >>= fromMaybeM (DashboardError.RoleDoesNotExist roleId)
  when (DDashboardRole.isBppSyncRole oldRole || DDashboardRole.isBppSyncRole newRole) $
    throwError DashboardError.RoleConversionNotAllowed
  rolesBefore <- FleetScope.rolesHeldBy person
  QDashboardPerson.updatePersonRole (Id personId) newRole
  AssignSync.syncPersonAssignments (Id personId)
  -- Only where fleet scope is enforced does a role change how this person may log in.
  whenM (FleetScope.reachesEnforcedMerchant (Id personId)) $
    FleetScope.endSessionsOnTwoFaRoleGrant (Id personId) rolesBefore newRole

-- | The requestor id these driver-document endpoints expect, which is NOT
-- simply the caller.
--
-- provider-dashboard computed it as @determineRequestorId@: it is sent only
-- when the merchant has no fleet-member hierarchy AND the caller is neither an
-- admin nor the driver themselves. Sending the caller unconditionally would
-- change who the application server treats as acting on the document.
dashboardRequestorIdForDriver :: DashboardUser -> Text -> Maybe Text
dashboardRequestorIdForDriver dashboardUser driverId =
  case dashboardUser.merchant.hasFleetMemberHierarchy of
    Just False
      | not (DDashboardPerson.isAdmin dashboardUser.person || dashboardUser.personId.getId == driverId) ->
        Just dashboardUser.personId.getId
    _ -> Nothing

-- | Clear (or set) a dashboard user's verified flag.
--
-- provider-dashboard did this itself after unlinking a mandatory document; the
-- flag lives in the dashboard database, so the write has to happen here when
-- the route is served directly.
updateDashboardPersonVerified :: (DashboardAuthFlow m r, BeamFlow m r) => Text -> Bool -> m ()
updateDashboardPersonVerified personId verified =
  runInDashboardDb $ QDashboardPerson.updatePersonVerifiedStatus (Id personId) verified

syncDashboardPersonVerified :: (DashboardAuthFlow m r, BeamFlow m r) => Text -> Bool -> m ()
syncDashboardPersonVerified personId verified =
  runInDashboardDb $ do
    mbPerson <- QDashboardPerson.findById (Id personId)
    whenJust mbPerson $ \person ->
      when (person.verified /= Just verified) $
        QDashboardPerson.updatePersonVerifiedStatus (Id personId) verified

-- | A fleet approval or rejection, checked before the application server records it and applied to the
-- dashboard's own rows after it accepted. A fleet created as a scope has no dashboard person (only a fleet
-- that was someone's login does), so the person is optional; the role assignments on the fleet are
-- updated either way.
data DashboardAccountVerification
  = ApproveDashboardAccount (Id DDashboardPerson.Person) (Maybe DDashboardPerson.Person)
  | RejectDashboardAccount (Id DDashboardPerson.Person) (Maybe DDashboardPerson.Person) (Maybe Text)

-- | The account, when there is one, must belong to the caller's merchant.
-- A fleet created as a scope has no dashboard person (plan step 3.4: verifyAccount stops looking one up),
-- so approval and rejection no longer require one; an older fleet's person is still updated.
validateDashboardAccountVerification :: (DashboardAuthFlow m r, BeamFlow m r) => DashboardUser -> Text -> Bool -> Maybe Text -> m DashboardAccountVerification
validateDashboardAccountVerification reviewer fleetOwnerId approved mbReason = do
  let personId = Id fleetOwnerId
  mbPerson <- runInDashboardDb $ QDashboardPerson.findById personId
  whenJust mbPerson $ \person ->
    whenJust person.merchantId $ \personMerchantId ->
      unless (personMerchantId == reviewer.merchant.id) $ throwError (PersonDoesNotExist fleetOwnerId)
  pure $
    if approved
      then ApproveDashboardAccount personId mbPerson
      else RejectDashboardAccount personId mbPerson mbReason

-- | Approving marks the account verified and gives the owner back their own access to the fleet, which a
-- rejection closed. Rejecting acts on the fleet only (plan step 3.4): the application server has already
-- disabled the fleet, and here every role assignment on it is revoked, so anyone who worked on it has to be
-- invited again. Under ENFORCE nothing is deleted and no session is ended, because the same person may hold other
-- roles or other fleets; elsewhere the owner's sessions end and their person is soft-deleted, as before fleet scope. When the fleet is also someone's login (an older fleet), that person's verified flag is
-- cleared, which is what the pre-ENFORCE fleet gate reads, so it keeps blocking fleet writes as before.
applyDashboardAccountVerification :: (DashboardAuthFlow m r, BeamFlow m r) => DashboardUser -> DashboardAccountVerification -> m ()
applyDashboardAccountVerification dashboardUser = \case
  ApproveDashboardAccount personId mbPerson -> runInDashboardDb $ do
    whenJust mbPerson $ \person -> do
      unless (person.verified == Just True) $ QDashboardPerson.updatePersonVerifiedStatus personId True
      QDashboardPerson.updatePersonApprovedBy personId dashboardUser.personId
    -- Approving is what opens the owner's own fleet again after a rejection; a plain sync leaves it closed.
    AssignSync.restoreOwnFleetAndSync personId
  RejectDashboardAccount personId mbPerson mbReason -> runInDashboardDb $ do
    AssignSync.revokeAllOnFleet dashboardUser.merchant.id personId
    whenJust mbPerson $ \person ->
      if dashboardUser.merchant.fleetScopeMode == DFSM.ENFORCE
        then do
          when (person.verified == Just True) $ QDashboardPerson.updatePersonVerifiedStatus personId False
          QDashboardPerson.updatePersonRejectedBy personId dashboardUser.personId
        else do
          -- Fleet scope not enforced: as before it, the rejected owner's sessions end and their dashboard person is
          -- soft-deleted, since there the person is the fleet's only way in.
          DashboardCommon.cleanCachedTokens personId
          QDashboardRegistrationToken.deleteAllByPersonId personId
          QDashboardPerson.softDeletePerson personId mbReason
          QDashboardPerson.updatePersonRejectedBy personId dashboardUser.personId

revokeDashboardSessions :: (DashboardAuthFlow m r, BeamFlow m r) => Id DDashboardPerson.Person -> m ()
revokeDashboardSessions personId =
  runInDashboardDb $ do
    DashboardCommon.cleanCachedTokens personId
    QDashboardRegistrationToken.deleteAllByPersonId personId

-- | What the dashboard resolved before forwarding a fleet-owner registration.
data FleetOwnerRegistration = FleetOwnerRegistration
  { -- | the person the fleet is being registered for, which is the caller only
    -- when the caller is themselves a fleet owner
    fleetOwnerId :: Text,
    requestorId :: Text,
    adminApprovalRequired :: Maybe Bool,
    normalizedEmail :: Maybe Text,
    -- | whether the merchant wants the strict name validation
    strongNameCheck :: Bool
  }

-- | The checks provider-dashboard ran before forwarding a fleet-owner
-- registration (@Domain.Action.ProviderPlatform.Fleet.RegistrationV2.postRegistrationV2Register'@).
--
-- All of it reads the dashboard database: who the fleet owner is, whether the
-- caller may register for them, and whether the e-mail is already taken.
beginFleetOwnerRegistration ::
  (DashboardAuthFlow m r, BeamFlow m r, EncFlow m r) =>
  DashboardUser ->
  City.City ->
  Maybe Text ->
  Maybe Text ->
  m FleetOwnerRegistration
beginFleetOwnerRegistration dashboardUser opCity mbEmail mbPersonId = do
  let merchant = dashboardUser.merchant
      requestorId = dashboardUser.personId.getId
      mbNormalizedEmail = T.toLower <$> mbEmail
  unless (opCity `elem` merchant.supportedOperatingCities) $
    throwError (InvalidRequest "Invalid request city is not supported by Merchant")
  runInDashboardDb $ do
    fleetOwner <-
      if DDashboardPerson.isFleetOwner dashboardUser.person
        then do
          when (isJust mbPersonId && mbPersonId /= Just requestorId) $ throwError AccessDenied
          pure dashboardUser.person
        else do
          personId <- mbPersonId & fromMaybeM (InvalidRequest "personId required")
          person <- QDashboardPerson.findById (Id personId) >>= fromMaybeM (PersonDoesNotExist personId)
          unless (DDashboardPerson.isFleetOwner person) $
            throwError (InvalidRequest "Person should be fleet owner")
          pure person
    whenJust mbNormalizedEmail $ \normalizedEmail -> do
      fleetOwnerEmail <- forM fleetOwner.email decrypt
      unless (mbNormalizedEmail == (T.toLower <$> fleetOwnerEmail)) $
        unlessM (isNothing <$> QDashboardPerson.findByEmail normalizedEmail) $
          throwError (InvalidRequest "Email already registered")
    pure
      FleetOwnerRegistration
        { fleetOwnerId = fleetOwner.id.getId,
          requestorId,
          adminApprovalRequired = merchant.requireAdminApprovalForFleetOnboarding,
          normalizedEmail = mbNormalizedEmail,
          strongNameCheck = fromMaybe True merchant.isStrongNameCheckRequired
        }

-- | The dashboard-database writes provider-dashboard made after the
-- application server accepted the registration: the fleet owner's name, e-mail
-- and role are kept in step, and they are marked verified once enabled.
completeFleetOwnerRegistration ::
  (DashboardAuthFlow m r, BeamFlow m r, EncFlow m r) =>
  Text ->
  Maybe Text ->
  Text ->
  Text ->
  Maybe DFO.FleetType ->
  Bool ->
  m ()
completeFleetOwnerRegistration fleetOwnerId mbNormalizedEmail firstName lastName mbFleetType enabled = do
  encEmail :: Maybe (EncryptedHashed Text) <- forM mbNormalizedEmail encrypt
  runInDashboardDb $ do
    fleetOwner <- QDashboardPerson.findById (Id fleetOwnerId) >>= fromMaybeM (PersonDoesNotExist fleetOwnerId)
    let mbFleetRole = mfilter (\fleetRole -> Just fleetRole /= fleetOwner.dashboardAccessType) (fleetOwnerAccessType <$> mbFleetType)
    mbFleetOwnerRole <- forM mbFleetRole $ \fleetRole ->
      QDashboardRole.findByDashboardAccessType fleetRole
        >>= fromMaybeM (DashboardError.RoleDoesNotExist $ show fleetRole)
    when enabled $
      unless (fleetOwner.verified == Just True) $
        QDashboardPerson.updatePersonVerifiedStatus fleetOwner.id True
    let updFleetOwner = fleetOwner {DDashboardPersonE.firstName = firstName, DDashboardPersonE.lastName = lastName, DDashboardPersonE.email = maybe fleetOwner.email Just encEmail} :: DDashboardPerson.Person
    QDashboardPerson.updatePerson updFleetOwner.id updFleetOwner
    whenJust mbFleetOwnerRole $ \fleetOwnerRole -> do
      QDashboardPerson.updatePersonRole updFleetOwner.id fleetOwnerRole
      DashboardCapability.invalidatePerson updFleetOwner.id
    AssignSync.syncPersonAssignments updFleetOwner.id

fleetOwnerAccessType :: DFO.FleetType -> DDashboardRole.DashboardAccessType
fleetOwnerAccessType = \case
  DFO.RENTAL_FLEET -> DDashboardRole.RENTAL_FLEET_OWNER
  DFO.NORMAL_FLEET -> DDashboardRole.FLEET_OWNER
  DFO.BUSINESS_FLEET -> DDashboardRole.FLEET_OWNER
  DFO.NORMAL_PRIVATE_VEHICLE_FLEET -> DDashboardRole.FLEET_OWNER
  DFO.DRIVER_PAID_FLEET -> DDashboardRole.FLEET_OWNER

-- | The role a fleet login moves to for its new type, read before the type is saved so a missing role refuses the save.
--   Nothing when the login has it already or is no fleet (an operator or an admin keeps its role).
fleetOwnerRoleSwitch :: (DashboardAuthFlow m r, BeamFlow m r) => Text -> DFO.FleetType -> m (Maybe (Id DDashboardPerson.Person, DDashboardRole.Role))
fleetOwnerRoleSwitch fleetOwnerId fleetType = runInDashboardDb $ do
  let fleetRole = fleetOwnerAccessType fleetType
  mbFleetOwner <- QDashboardPerson.findById (Id fleetOwnerId)
  forM (mfilter (\fleetOwner -> DDashboardPerson.isFleetOwner fleetOwner && fleetOwner.dashboardAccessType /= Just fleetRole) mbFleetOwner) $ \fleetOwner ->
    (fleetOwner.id,) <$> (QDashboardRole.findByDashboardAccessType fleetRole >>= fromMaybeM (DashboardError.RoleDoesNotExist $ show fleetRole))

-- | Every writer of a person's role keeps their role assignments in step (plan step 1.5).
setFleetOwnerRole :: (DashboardAuthFlow m r, BeamFlow m r) => (Id DDashboardPerson.Person, DDashboardRole.Role) -> m ()
setFleetOwnerRole (fleetOwnerId, fleetOwnerRole) = runInDashboardDb $ do
  QDashboardPerson.updatePersonRole fleetOwnerId fleetOwnerRole
  AssignSync.syncPersonAssignments fleetOwnerId
  -- The cached capabilities are per person; the next call reads the new role's.
  DashboardCapability.invalidatePerson fleetOwnerId

-- | The caller's display name, as the joining-OTP endpoints expect it.
--
-- Their "Helper" variant takes it as a path capture; provider-dashboard looked
-- the person up and passed @firstName <> " " <> lastName@.
dashboardRequestorName :: DashboardUser -> Text
dashboardRequestorName dashboardUser =
  dashboardUser.person.firstName <> " " <> dashboardUser.person.lastName

-- | The caller's email, decrypted; 'Nothing' when the dashboard person has none.
--
-- RADAR desk writes are attributed to it; provider-dashboard decrypted
-- @person.email@ from its session and passed it along with the name.
dashboardRequestorEmail :: EncFlow m r => DashboardUser -> m (Maybe Text)
dashboardRequestorEmail dashboardUser = traverse decrypt dashboardUser.person.email

-- | Which of @cities@ the caller may act on for the merchant with this short
-- id, as @merchant_access@ records it. 'Nothing' when no such merchant exists.
--
-- provider-dashboard checked this per merchant and city before forwarding a
-- bulk rollout; the application server has no view of either table, so a route
-- served directly has to check it here.
--
-- When only a role held beside the caller's own allows the call, they may act only on the cities that
-- role covers, in the session's merchant.
requestorCityAccess :: DashboardAuthFlow m r => DashboardUser -> Text -> [City.City] -> m (Maybe ([City.City], [City.City]))
requestorCityAccess dashboardUser merchantShortId cities = runInDashboardDb $ do
  mbMerchant <- QDashboardMerchant.findByShortId (ShortId merchantShortId)
  forM mbMerchant $ \merchant -> do
    reachable <-
      filterM
        (fmap isJust . QDashboardAccess.findByPersonIdAndMerchantIdAndCity dashboardUser.personId merchant.id)
        cities
    let coveredByRole city = maybe True (\limit -> merchant.id == dashboardUser.merchant.id && city `elem` limit) dashboardUser.scope.limitedToCities
        allowed = filter coveredByRole reachable
    pure (allowed, filter (`notElem` allowed) cities)

-- | Whether the caller effectively holds @capabilityId@: role capabilities plus
-- live per-person GRANTs, minus live DENYs. SUPER_ADMIN holds every
-- capability, as in 'DashboardCapability.enforce'.
--
-- For capabilities that widen what a handler returns rather than gate the
-- endpoint (e.g. @support.radar.read_all@). Reads the same cached set the
-- auth layer resolved for this request.
requestorHasCapability :: DashboardAuthFlow m r => DashboardUser -> Text -> m Bool
requestorHasCapability dashboardUser capabilityId = runInDashboardDb $ do
  access <- DashboardCapability.resolveAccess dashboardUser.personId dashboardUser.person.roleId
  pure (access.adminTier == DDashboardCapability.superAdminTier || capabilityId `elem` access.capabilities)
