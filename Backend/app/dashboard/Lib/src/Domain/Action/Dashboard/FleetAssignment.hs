{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The life of a fleet assignment: offered to a person, accepted by them, handed over, revoked.
-- A fleet is a scope, not a login, so who may work on it is a set of assignments on that scope.
module Domain.Action.Dashboard.FleetAssignment
  ( FleetAssignmentAPIEntity (..),
    PersonAssignmentAPIEntity (..),
    InviteToFleetReq (..),
    listFleetAssignments,
    listPersonAssignments,
    listMyFleetAssignments,
    inviteToFleet,
    acceptFleetAssignment,
    revokeFleetAssignment,
  )
where

import Data.List (nub, sortOn)
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.AssignmentSync as AssignSync
import qualified Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as DAccessFields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonRoleAssignment as QPRA
import qualified Storage.Queries.Role as QRole
import qualified Tools.Auth.Common as Auth
import Tools.Auth.Dashboard (TokenInfo (..))
import qualified Tools.Auth.FleetScope as FleetScope
import Tools.Error

data FleetAssignmentAPIEntity = FleetAssignmentAPIEntity
  { id :: Id DPRA.PersonRoleAssignment,
    personId :: Id DP.Person,
    roleId :: Id DRole.Role,
    fleetId :: Text,
    status :: DPRA.AssignmentStatus,
    grantedBy :: Maybe (Id DP.Person),
    handoverFrom :: Maybe (Id DP.Person),
    createdAt :: UTCTime,
    -- | Filled in the list of everyone on a fleet, where the ids alone say nothing to the reader.
    personName :: Maybe Text,
    roleName :: Maybe Text,
    -- | Filled on an offer in the caller's own list: who made it. The fleet's name is not kept in this database.
    grantedByName :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data InviteToFleetReq = InviteToFleetReq
  { -- | The person to invite, by their dashboard e-mail.
    email :: Text,
    -- | When true, the inviter's own assignment on the fleet is revoked once the invitee accepts. This
    -- is how a fleet is handed over.
    handover :: Bool
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | One of a person's role assignments, whatever its scope: a merchant, a city or a fleet.
data PersonAssignmentAPIEntity = PersonAssignmentAPIEntity
  { id :: Id DPRA.PersonRoleAssignment,
    roleId :: Id DRole.Role,
    roleName :: Text,
    scopeType :: DPRA.ScopeType,
    scopeId :: Text,
    status :: DPRA.AssignmentStatus,
    grantedBy :: Maybe (Id DP.Person),
    -- | A city or merchant role an admin granted beside the person's own, which can be revoked on its own.
    manuallyGranted :: Bool,
    handoverFrom :: Maybe (Id DP.Person),
    createdAt :: UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

toEntity :: DPRA.PersonRoleAssignment -> FleetAssignmentAPIEntity
toEntity a =
  FleetAssignmentAPIEntity
    { id = a.id,
      personId = a.personId,
      roleId = a.roleId,
      fleetId = a.scopeId,
      status = a.status,
      grantedBy = a.grantedBy,
      handoverFrom = a.handoverFrom,
      createdAt = a.createdAt,
      personName = Nothing,
      roleName = Nothing,
      grantedByName = Nothing
    }

-- | Whether the caller may change a fleet's assignments (invite, revoke): they hold an active fleet admin role on it
-- ('fleetAdminRoles'), or they are an admin of the fleet's merchant, who is not tied to any one fleet. Anyone else
-- on the fleet, such as a member, may see the assignments ('mayViewFleet') but not change them.
mayManageFleet :: BeamFlow m r => TokenInfo -> Text -> m Bool
mayManageFleet = mayActOnFleet True

-- | Whether the caller may see a fleet's assignments: they hold any active assignment on it, or 'mayManageFleet'.
mayViewFleet :: BeamFlow m r => TokenInfo -> Text -> m Bool
mayViewFleet = mayActOnFleet False

-- | The session names no merchant (one token per person), so the fleet's merchant is read from the
-- fleet's own assignments: a fleet id belongs to one merchant. An admin needs access to that merchant
-- ('QAccess'); a fleet with no assignment at all has no merchant to check, and is left to admins, as before.
mayActOnFleet :: BeamFlow m r => Bool -> TokenInfo -> Text -> m Bool
mayActOnFleet needFleetAdmin tokenInfo fleetId = do
  held <- QPRA.findAllByScopeAnyMerchant DPRA.FLEET fleetId
  let mine = [a | a <- held, a.personId == tokenInfo.personId, a.status == DPRA.ACTIVE]
  holdsEnough <- if needFleetAdmin then not . null <$> fleetAdminsAmong mine else pure (not (null mine))
  if holdsEnough
    then pure True
    else do
      person <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonDoesNotExist tokenInfo.personId.getId)
      role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
      if not (isMerchantAdminRole role.dashboardAccessType)
        then pure False
        else case nub (map (.merchantId) held) of
          [] -> pure True
          merchantIds -> or <$> mapM (fmap (not . null) . QAccess.findByPersonIdAndMerchantId person.id) merchantIds

requireMayManage :: BeamFlow m r => TokenInfo -> Text -> m ()
requireMayManage tokenInfo fleetId = do
  allowed <- mayManageFleet tokenInfo fleetId
  unless allowed $ throwError FleetOutOfScope

requireMayView :: BeamFlow m r => TokenInfo -> Text -> m ()
requireMayView tokenInfo fleetId = do
  allowed <- mayViewFleet tokenInfo fleetId
  unless allowed $ throwError FleetOutOfScope

-- | Fleet assignments are a fleet scope feature: on a merchant that has it off they are refused, so nobody invites,
-- accepts or revokes something that gives no access there. A merchant that cannot be found counts as off.
requireFleetScopeOn :: BeamFlow m r => Maybe (Id DMerchant.Merchant) -> m ()
requireFleetScopeOn mbMerchantId = do
  mbMerchant <- maybe (pure Nothing) QMerchant.findById mbMerchantId
  when (maybe True ((== DFSM.OFF) . (.fleetScopeMode)) mbMerchant) $
    throwError $ InvalidRequest "Fleet scope is off for this merchant"

-- | Of these assignments, the ones on a merchant that has fleet scope on. The lists that span merchants keep to
-- those, row by row: a person reaches several merchants and holds assignments in any of them, so their home merchant
-- says nothing about the rest. A merchant that cannot be found counts as off.
onFleetScopeMerchants :: BeamFlow m r => [DPRA.PersonRoleAssignment] -> m [DPRA.PersonRoleAssignment]
onFleetScopeMerchants assignments = do
  merchants <- QMerchant.findAllByIds (nub (map (.merchantId) assignments))
  let onIds = [m.id | m <- merchants, m.fleetScopeMode /= DFSM.OFF]
  pure [a | a <- assignments, a.merchantId `elem` onIds]

-- | The caller's home merchant, for a fleet that has no assignment to read its merchant from.
homeMerchantOf :: BeamFlow m r => TokenInfo -> m (Maybe (Id DMerchant.Merchant))
homeMerchantOf tokenInfo = (>>= (.merchantId)) <$> QP.findById tokenInfo.personId

-- | These persons' names, read together.
namesOf :: BeamFlow m r => [Id DP.Person] -> m [(Id DP.Person, Text)]
namesOf ids = map (\p -> (p.id, T.strip (p.firstName <> " " <> p.lastName))) <$> QP.findAllByIds (nub ids)

-- | Everyone who holds or was offered a role on the fleet.
listFleetAssignments :: BeamFlow m r => TokenInfo -> Text -> m [FleetAssignmentAPIEntity]
listFleetAssignments tokenInfo fleetId = do
  requireMayView tokenInfo fleetId
  held <- QPRA.findAllByScopeAnyMerchant DPRA.FLEET fleetId
  -- A fleet id belongs to one merchant, read from its assignments. A fleet with none is judged by the caller's merchant.
  requireFleetScopeOn =<< maybe (homeMerchantOf tokenInfo) (pure . Just) (listToMaybe (map (.merchantId) held))
  personNames <- namesOf (map (.personId) held)
  roles <- QRole.findAllByIds (nub (map (.roleId) held))
  let roleNames = [(r.id, r.name) | r <- roles]
  pure
    [ (toEntity a) {personName = lookup a.personId personNames, roleName = lookup a.roleId roleNames}
      | a <- held
    ]

-- | Every role a person holds or was offered, on every merchant that has fleet scope on (the session names none),
-- with the scope each applies to. A person may read
-- their own; reading someone else's takes an admin-tier role.
listPersonAssignments :: BeamFlow m r => TokenInfo -> Id DP.Person -> m [PersonAssignmentAPIEntity]
listPersonAssignments tokenInfo personId = do
  onFleetScope <- onFleetScopeMerchants =<< QPRA.findAllByPersonId personId
  -- Someone else's assignments: an admin sees them only on the merchants they have access to themselves, as
  -- 'mayActOnFleet' does.
  held <-
    if personId == tokenInfo.personId
      then pure onFleetScope
      else do
        caller <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonDoesNotExist tokenInfo.personId.getId)
        callerRole <- QRole.findById caller.roleId >>= fromMaybeM (RoleDoesNotExist caller.roleId.getId)
        unless (isMerchantAdminRole callerRole.dashboardAccessType) $ throwError $ RoleNotPermitted (show DRole.MERCHANT_ADMIN)
        callerMerchants <- nub . map (.merchantId) <$> QAccess.findAllMerchantAccessByPersonId caller.id
        pure [a | a <- onFleetScope, a.merchantId `elem` callerMerchants]
  roles <- map (\r -> (r.id, r.name)) <$> QRole.findAllByIds (nub (map (.roleId) held))
  pure
    [ PersonAssignmentAPIEntity
        { id = a.id,
          roleId = a.roleId,
          roleName = fromMaybe a.roleId.getId (lookup a.roleId roles),
          scopeType = a.scopeType,
          scopeId = a.scopeId,
          status = a.status,
          grantedBy = a.grantedBy,
          manuallyGranted = a.manuallyGranted,
          handoverFrom = a.handoverFrom,
          createdAt = a.createdAt
        }
      | a <- held
    ]

-- | The offers made to the caller, and the fleets they hold, on every merchant that has fleet scope on. This is where a person
-- finds an offer to accept.
listMyFleetAssignments :: BeamFlow m r => TokenInfo -> m [FleetAssignmentAPIEntity]
listMyFleetAssignments tokenInfo = do
  mine <- onFleetScopeMerchants =<< QPRA.findAllByPersonId tokenInfo.personId
  let shown = [a | a <- mine, a.scopeType == DPRA.FLEET, a.status /= DPRA.REVOKED]
  inviterNames <- namesOf [inviter | a <- shown, a.status == DPRA.INVITED, Just inviter <- [a.grantedBy]]
  pure
    [ (toEntity a) {grantedByName = if a.status == DPRA.INVITED then a.grantedBy >>= (`lookup` inviterNames) else Nothing}
      | a <- shown
    ]

-- | Offer a person a role on the fleet. The offer does nothing until they accept it.
inviteToFleet :: (BeamFlow m r, EncFlow m r, Redis.HedisFlow m r) => TokenInfo -> Text -> InviteToFleetReq -> m FleetAssignmentAPIEntity
inviteToFleet tokenInfo fleetId req = do
  requireMayManage tokenInfo fleetId
  invitee <- QP.findByEmail req.email >>= maybe (cannotInvite fleetId "no dashboard account") pure
  -- An operator reaches a fleet through the operator link, never through a role on it: fleet scope passes an
  -- operator over, so a role offered to one would give nothing it claims to.
  inviteeRole <- QRole.findById invitee.roleId >>= fromMaybeM (RoleDoesNotExist invitee.roleId.getId)
  when (inviteeRole.dashboardAccessType == DRole.DASHBOARD_OPERATOR) $
    cannotInvite fleetId "an operator, who is linked to a fleet instead"
  held <- QPRA.findAllByScopeAnyMerchant DPRA.FLEET fleetId
  -- The invitee gets the role the fleet's admins hold (v1 has one fleet role per fleet type): that of its earliest
  -- active admin, never a member's role. A fleet with no active admin, one that was closed, gives the role of its
  -- latest admin assignment, whatever its status, else of its latest assignment.
  activeAdmins <- fleetAdminsAmong (sortOn (.createdAt) [a | a <- held, a.status == DPRA.ACTIVE])
  pastAdmins <- fleetAdminsAmong (reverse (sortOn (.createdAt) held))
  let candidates = activeAdmins <> pastAdmins <> reverse (sortOn (.createdAt) held)
  -- A disabled role is never offered: it grants nothing.
  disabledRoleIds <- map (.id) . filter ((== Just True) . (.isDisabled)) <$> QRole.findAllByIds (nub (map (.roleId) candidates))
  (roleId, fleetMerchantId) <- case [(a.roleId, a.merchantId) | a <- candidates, a.roleId `notElem` disabledRoleIds] of
    r : _ -> pure r
    [] -> throwError $ InvalidRequest "This fleet has no role that can be offered"
  requireFleetScopeOn (Just fleetMerchantId)
  -- Under the fleet's lock, and read again under it: two offers to the same person at once would otherwise both see
  -- no offer and both write one, or both write the same revoked row back.
  withFleetAssignmentsLocked fleetMerchantId fleetId $ do
    heldNow <- QPRA.findAllByScopeAnyMerchant DPRA.FLEET fleetId
    let earlier = find (\a -> a.personId == invitee.id && a.roleId == roleId) heldNow
    when (any (\a -> a.status `elem` [DPRA.ACTIVE, DPRA.INVITED]) earlier) $
      throwError $ InvalidRequest "This person already holds or has been offered a role on the fleet"
    -- Someone who was on the fleet before has a revoked row for this role, and there can be only one.
    assignmentId <- maybe generateGUID (pure . (.id)) earlier
    now <- getCurrentTime
    let assignment =
          DPRA.PersonRoleAssignment
            { id = assignmentId,
              personId = invitee.id,
              roleId = roleId,
              scopeType = DPRA.FLEET,
              scopeId = fleetId,
              merchantId = fleetMerchantId,
              status = DPRA.INVITED,
              grantedBy = Just tokenInfo.personId,
              manuallyGranted = False,
              handoverFrom = if req.handover then Just tokenInfo.personId else Nothing,
              createdAt = now,
              updatedAt = now
            }
    if isJust earlier then QPRA.offerAgain assignment else QPRA.create assignment
    pure $ toEntity assignment

-- | Refuse an invite. An email with no dashboard account and one that cannot be invited get the same answer, so the
-- invite does not tell a fleet's admin which emails have an account; the reason is logged.
cannotInvite :: BeamFlow m r => Text -> Text -> m a
cannotInvite fleetId reason = do
  logInfo $ "Fleet invite refused for fleet " <> fleetId <> ": " <> reason
  throwError $ InvalidRequest "This email cannot be invited to a fleet"

-- | Accept an offer. If it was a handover, the previous admin's assignment is revoked in the same step,
-- so the fleet is never left without an active admin.
acceptFleetAssignment :: (BeamFlow m r, Auth.AuthFlow m r, Redis.HedisFlow m r) => TokenInfo -> Id DPRA.PersonRoleAssignment -> m APISuccess
acceptFleetAssignment tokenInfo assignmentId = do
  offered <- QPRA.findById assignmentId >>= fromMaybeM (InvalidRequest "No such offer")
  unless (offered.personId == tokenInfo.personId) $ throwError AccessDenied
  requireFleetScopeOn (Just offered.merchantId)
  withFleetAssignmentsLocked offered.merchantId offered.scopeId $ do
    -- Read again under the lock: the offer may have been revoked, or answered, since it was first read.
    assignment <- QPRA.findById assignmentId >>= fromMaybeM (InvalidRequest "No such offer")
    unless (assignment.status == DPRA.INVITED && assignment.scopeType == DPRA.FLEET) $
      throwError $ InvalidRequest "This offer is not waiting for an answer"
    person <- QP.findById assignment.personId >>= fromMaybeM (PersonDoesNotExist assignment.personId.getId)
    rolesBefore <- FleetScope.rolesHeldBy person
    QPRA.activateIfInvited assignment.id
    accepted <- QPRA.findById assignment.id
    unless (((.status) <$> accepted) == Just DPRA.ACTIVE) $
      throwError $ InvalidRequest "This offer is not waiting for an answer"
    -- Only on a merchant in ENFORCE does the new assignment give access, so only there can an open session gain any.
    mbMerchant <- QMerchant.findById assignment.merchantId
    when (((.fleetScopeMode) <$> mbMerchant) == Just DFSM.ENFORCE) $
      QRole.findById assignment.roleId >>= mapM_ (FleetScope.endSessionsOnTwoFaRoleGrant assignment.personId rolesBefore)
    whenJust assignment.handoverFrom $ \previous -> do
      held <- QPRA.findAllByScope DPRA.FLEET assignment.scopeId assignment.merchantId
      let handedOver = [a | a <- held, a.personId == previous, a.status == DPRA.ACTIVE]
      QPRA.updateStatusByIds DPRA.REVOKED (map (.id) handedOver)
      -- A handover that would leave the fleet with no admin leaves the previous one in place.
      removedAdmins <- fleetAdminsAmong handedOver
      unless (null removedAdmins) $
        void $ restoreIfNoActiveAdmin assignment.merchantId assignment.scopeId (map (.id) removedAdmins)
    pure Success

-- | Take a role away. A fleet always keeps one active admin: revoking the last one is refused, unless
-- the caller is a merchant admin, who can close a fleet's access altogether. Only an assignment holding a
-- fleet admin role counts as an admin, so a fleet with one admin and some staff still keeps its admin.
--
-- Nobody revokes their own assignment: a person leaves a fleet by handing it over (an invite with handover), or
-- another admin, or a merchant admin, takes their role away. The one exception is an offer made to the caller that is
-- still waiting for an answer: revoking it is how they decline it.
revokeFleetAssignment :: (BeamFlow m r, Redis.HedisFlow m r) => TokenInfo -> Id DPRA.PersonRoleAssignment -> m APISuccess
revokeFleetAssignment tokenInfo assignmentId = do
  target <- QPRA.findById assignmentId >>= fromMaybeM (InvalidRequest "No such assignment")
  unless (target.scopeType == DPRA.FLEET) $ throwError $ InvalidRequest "Not a fleet assignment"
  let ownRow = target.personId == tokenInfo.personId
      declining = ownRow && target.status == DPRA.INVITED
  when (ownRow && not declining) $
    throwError $ InvalidRequest "You cannot revoke your own access to a fleet. Hand the fleet over instead"
  requireFleetScopeOn (Just target.merchantId)
  -- The invitee declining their own offer is not managing the fleet.
  unless declining $ requireMayManage tokenInfo target.scopeId
  withFleetAssignmentsLocked target.merchantId target.scopeId $ do
    -- Read again under the lock, so two admins revoking each other cannot both see the other still active.
    assignment <- QPRA.findById assignmentId >>= fromMaybeM (InvalidRequest "No such assignment")
    -- A decline only takes back an offer still waiting: one accepted meanwhile is the person's access now.
    when (declining && assignment.status /= DPRA.INVITED) $
      throwError $ InvalidRequest "This offer is not waiting for an answer"
    held <- QPRA.findAllByScope DPRA.FLEET assignment.scopeId assignment.merchantId
    activeAdmins <- fleetAdminsAmong [a | a <- held, a.status == DPRA.ACTIVE]
    let isActiveAdmin = any ((== assignment.id) . (.id)) activeAdmins
        otherAdmins = filter ((/= assignment.id) . (.id)) activeAdmins
        keepOneAdmin = throwError $ InvalidRequest "A fleet must keep one active admin"
    -- Whether this removal has to leave an admin behind: it takes an admin away, and the caller is not an admin of the
    -- fleet's own merchant (admin tier with access to that merchant), the only one who may close a fleet's access.
    mustKeepOne <-
      if not isActiveAdmin
        then pure False
        else do
          person <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonDoesNotExist tokenInfo.personId.getId)
          role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
          merchantAdmin <-
            if isMerchantAdminRole role.dashboardAccessType
              then not . null <$> QAccess.findByPersonIdAndMerchantId person.id assignment.merchantId
              else pure False
          pure $ not merchantAdmin
    when (mustKeepOne && null otherAdmins) keepOneAdmin
    QPRA.updateStatus DPRA.REVOKED assignment.id
    when mustKeepOne $ do
      restored <- restoreIfNoActiveAdmin assignment.merchantId assignment.scopeId [assignment.id]
      when restored keepOneAdmin
    pure Success

-- | The dashboard roles that administer a merchant, and so may act on any of its fleets (with access to the
-- merchant): invite to and revoke from a fleet, read anyone's assignments, close a fleet's last admin. Narrower than
-- 'DPerson.isAdminTier', which also counts the ticket and release dashboards' admins, who have nothing to do with
-- fleets.
isMerchantAdminRole :: DRole.DashboardAccessType -> Bool
isMerchantAdminRole = (`elem` [DRole.DASHBOARD_ADMIN, DRole.MERCHANT_ADMIN])

-- | The roles that make someone an admin of a fleet.
fleetAdminRoles :: [DRole.DashboardAccessType]
fleetAdminRoles = [DRole.FLEET_OWNER, DRole.RENTAL_FLEET_OWNER]

-- | Of these assignments, the ones that hold a fleet admin role.
fleetAdminsAmong :: BeamFlow m r => [DPRA.PersonRoleAssignment] -> m [DPRA.PersonRoleAssignment]
fleetAdminsAmong assignments = do
  roles <- QRole.findAllByIds (nub (map (.roleId) assignments))
  let adminRoleIds = [r.id | r <- roles, r.dashboardAccessType `elem` fleetAdminRoles]
  pure [a | a <- assignments, a.roleId `elem` adminRoleIds]

-- | Call after revoking admin assignments. If the fleet is left with no active admin, they are made active
-- again and this answers True.
--
-- A check made before the write is not enough on its own: the lock below only orders the requests one
-- service handles, and the services share this database but need not share a Redis. Looking again after
-- the write covers that. Of the changes made at the same moment, the one that looks last sees all of their
-- writes, so a fleet cannot end up with no admin. At worst each of them is refused.
restoreIfNoActiveAdmin :: BeamFlow m r => Id DMerchant.Merchant -> Text -> [Id DPRA.PersonRoleAssignment] -> m Bool
restoreIfNoActiveAdmin merchantId fleetId revoked = do
  held <- QPRA.findAllByScope DPRA.FLEET fleetId merchantId
  activeAdmins <- fleetAdminsAmong [a | a <- held, a.status == DPRA.ACTIVE]
  let noneLeft = null activeAdmins
  when noneLeft $ QPRA.updateStatusByIds DPRA.ACTIVE revoked
  pure noneLeft

-- | Changes to a fleet's assignments that one service handles run one at a time per fleet. Another service
-- takes its own lock; 'restoreIfNoActiveAdmin' and 'QPRA.activateIfInvited' cover that.
-- | 'AssignSync.withFleetAssignmentsLocked', shared with closing a fleet.
withFleetAssignmentsLocked :: (BeamFlow m r, Redis.HedisFlow m r) => Id DMerchant.Merchant -> Text -> m a -> m a
withFleetAssignmentsLocked = AssignSync.withFleetAssignmentsLocked
