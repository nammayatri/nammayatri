{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Keeps @person_role_assignment@ in step with the places that change a person's role or city
-- access. The one-off backfill only copies what exists on the day it runs; without this, a city
-- removed afterwards would leave its assignment behind, and a person created afterwards would have
-- none.
--
-- Every writer calls 'syncPersonAssignments' after it writes. The sync works from the person's
-- current role and city access, not from what the writer did, so it gives the same rows whichever
-- writer called it and however often it is called.
module Domain.Action.Dashboard.AssignmentSync
  ( syncPersonAssignments,
    syncPersonsAssignments,
    restoreOwnFleetAndSync,
    removePersonAssignments,
    assertNotSoleFleetHolder,
    revokeAllOnFleet,
    withFleetAssignmentsLocked,
  )
where

import Data.List (nub)
import qualified Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as DAccessFields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonRoleAssignment as QPRA
import qualified Storage.Queries.Role as QRole

data Wanted = Wanted
  { merchantId :: Id DMerchant.Merchant,
    scopeType :: DPRA.ScopeType,
    scopeId :: Text
  }

-- | Bring the person's city assignments and their own-fleet assignment in line with their current
-- role and city access: create what is missing, bring back what was revoked and is wanted again, and
-- revoke what is no longer wanted. Assignments on other people's fleets are not touched here.
--
-- A city or merchant role an admin granted by hand ('manuallyGranted') does not follow the person's own
-- role. It stays until it is revoked, or the person can no longer reach its city or merchant.
--
-- A fleet owner's own fleet is an assignment on a fleet, and their city access only routes requests.
-- An operator's fleet access is read from the operator association, so operators get no assignment.
-- Everyone else holds their role on each city they can reach.
--
-- A fleet owner's own fleet that has been closed stays closed: when they hold rows on it and none is active (the
-- fleet was handed over, rejected or its owner revoked), the sync neither brings a row back nor makes a new one,
-- whatever later changes their city access, profile or fleet type. Only approving the fleet opens it again
-- ('restoreOwnFleetAndSync'). A change of fleet type alone is no closing: the row of the old role is still active
-- when the sync moves the fleet to the new one.
syncPersonAssignments :: BeamFlow m r => Id DP.Person -> m ()
syncPersonAssignments personId = syncWith False [personId]

-- | 'syncPersonAssignments' for many people at once: their rows are read together, and each kind of write is one
-- query for all of them. What it writes is the same as syncing them one by one.
syncPersonsAssignments :: BeamFlow m r => [Id DP.Person] -> m ()
syncPersonsAssignments = syncWith False

-- | 'syncPersonAssignments' that first opens a closed own fleet again. Approving a fleet calls this, and nothing else.
restoreOwnFleetAndSync :: BeamFlow m r => Id DP.Person -> m ()
restoreOwnFleetAndSync personId = syncWith True [personId]

-- | What the sync writes for the people it syncs.
data SyncPlan = SyncPlan
  { reactivate :: [Id DPRA.PersonRoleAssignment],
    revokeSynced :: [Id DPRA.PersonRoleAssignment],
    revoke :: [Id DPRA.PersonRoleAssignment],
    toCreate :: [(DP.Person, Wanted)]
  }

instance Semigroup SyncPlan where
  SyncPlan a b c d <> SyncPlan a' b' c' d' = SyncPlan (a <> a') (b <> b') (c <> c') (d <> d')

instance Monoid SyncPlan where
  mempty = SyncPlan [] [] [] []

syncWith :: BeamFlow m r => Bool -> [Id DP.Person] -> m ()
syncWith _ [] = pure ()
syncWith restoreOwnFleet personIds' = do
  let personIds = nub personIds'
  persons <- QP.findAllByIds personIds
  unless (null persons) $ do
    roles <- QRole.findAllByIds (nub (map (.roleId) persons))
    accessAll <- QAccess.findAllMerchantAccessByPersonIds (map (.id) persons)
    heldAll <- QPRA.findAllByPersonIds (map (.id) persons)
    let plan =
          foldMap
            ( \person ->
                planFor
                  restoreOwnFleet
                  person
                  (find ((== person.roleId) . (.id)) roles)
                  (filter ((== person.id) . (.personId)) accessAll)
                  (filter ((== person.id) . (.personId)) heldAll)
            )
            persons
    QPRA.reactivateAsSynced plan.reactivate
    -- The writes below are conditional on what was read, so a role granted by hand in the meantime ('grantRole')
    -- is not taken back or turned into a synced one by this older read.
    QPRA.revokeSyncedByIds plan.revokeSynced
    QPRA.updateStatusByIds DPRA.REVOKED plan.revoke
    now <- getCurrentTime
    rows <- forM plan.toCreate $ \(person, w) -> do
      assignmentId <- generateGUID
      pure
        DPRA.PersonRoleAssignment
          { id = assignmentId,
            personId = person.id,
            roleId = person.roleId,
            scopeType = w.scopeType,
            scopeId = w.scopeId,
            merchantId = w.merchantId,
            status = DPRA.ACTIVE,
            grantedBy = Nothing,
            manuallyGranted = False,
            handoverFrom = Nothing,
            createdAt = now,
            updatedAt = now
          }
    QPRA.createMany rows

-- | What one person's rows need, from their role, their city access and every assignment they hold.
planFor :: Bool -> DP.Person -> Maybe DRole.Role -> [DAccessFields.MerchantAccess] -> [DPRA.PersonRoleAssignment] -> SyncPlan
planFor restoreOwnFleet person mbRole access allHeld =
  SyncPlan
    { reactivate = [a.id | a <- held, isWanted a, a.status /= DPRA.ACTIVE, mayOpen a.scopeType a.merchantId],
      revokeSynced = [a.id | a <- noLongerWanted, a.status /= DPRA.REVOKED],
      revoke = [a.id | a <- outOfReach, a.status /= DPRA.REVOKED],
      toCreate =
        [ (person, w)
          | w <- wanted,
            not (any (\a -> a.roleId == person.roleId && sameScope a w) held),
            mayOpen w.scopeType w.merchantId
        ]
    }
  where
    personId = person.id
    accessType = (.dashboardAccessType) <$> mbRole
    isFleetOwner = accessType `elem` [Just DRole.FLEET_OWNER, Just DRole.RENTAL_FLEET_OWNER]
    isOperator = accessType == Just DRole.DASHBOARD_OPERATOR
    wanted
      | isFleetOwner = [Wanted m DPRA.FLEET personId.getId | Just m <- [person.merchantId]]
      | isOperator || isNothing mbRole = []
      | otherwise = [Wanted a.merchantId DPRA.CITY (show a.operatingCity) | a <- access]
    ofType t = filter ((== t) . (.scopeType)) allHeld
    cityHeld = ofType DPRA.CITY
    merchantHeld = ofType DPRA.MERCHANT
    -- Only the person's own fleet is managed here; assignments on other fleets belong to the fleet flows.
    ownFleetHeld = filter (\a -> a.scopeId == personId.getId) (ofType DPRA.FLEET)
    held = cityHeld <> ownFleetHeld
    -- The own fleet on this merchant was closed: it has rows, and none of them is active.
    ownFleetClosed merchantId =
      let rows = filter ((== merchantId) . (.merchantId)) ownFleetHeld
       in not restoreOwnFleet && not (null rows) && all ((/= DPRA.ACTIVE) . (.status)) rows
    mayOpen scopeType merchantId = scopeType /= DPRA.FLEET || not (ownFleetClosed merchantId)
    sameScope a w = a.merchantId == w.merchantId && a.scopeType == w.scopeType && a.scopeId == w.scopeId
    isWanted a = a.roleId == person.roleId && any (sameScope a) wanted
    canReach a = case a.scopeType of
      DPRA.CITY -> any (\m -> m.merchantId == a.merchantId && show m.operatingCity == a.scopeId) access
      DPRA.MERCHANT -> any (\m -> m.merchantId == a.merchantId) access
      DPRA.FLEET -> True
    -- What the sync manages goes when it is no longer wanted; what was granted by hand goes when its
    -- city or merchant is out of the person's reach.
    noLongerWanted = [a | a <- held, not a.manuallyGranted, not (isWanted a)]
    outOfReach = [a | a <- cityHeld <> merchantHeld, a.manuallyGranted, not (canReach a)]

-- | Refuse to delete a person who is the only one linked to a fleet: every active assignment on it is theirs, so
-- removing them would leave the fleet with nobody to run it. Their own fleet does not count (an older fleet is its
-- owner's own login: it goes with them). Call it before anything of the person is deleted, so a refusal changes
-- nothing. Only fleets on a merchant in ENFORCE count, where the assignments are what runs a fleet; elsewhere a
-- person is deleted as before fleet scope.
assertNotSoleFleetHolder :: BeamFlow m r => Id DP.Person -> m ()
assertNotSoleFleetHolder personId = do
  held <- filter (\a -> a.status == DPRA.ACTIVE && a.scopeId /= personId.getId) <$> QPRA.findAllByPersonIdAndScopeType personId DPRA.FLEET
  merchants <- if null held then pure [] else QMerchant.findAllByIds (nub (map (.merchantId) held))
  let enforced = [m.id | m <- merchants, m.fleetScopeMode == DFSM.ENFORCE]
      fleets = nub [(a.merchantId, a.scopeId) | a <- held, a.merchantId `elem` enforced]
  forM_ fleets $ \(merchantId, fleetId) -> do
    onFleet <- QPRA.findAllByScope DPRA.FLEET fleetId merchantId
    unless (any (\a -> a.status == DPRA.ACTIVE && a.personId /= personId) onFleet) $
      throwError $ InvalidRequest $ "This person is the only one linked to fleet " <> fleetId <> ". Hand the fleet over to someone else before deleting them."

-- | Remove every assignment of a person who is being deleted. The table references person, so this
-- has to run before the person row goes.
removePersonAssignments :: BeamFlow m r => Id DP.Person -> m ()
removePersonAssignments = QPRA.deleteAllByPersonId

-- | Close a fleet's access: every active or pending assignment on it is revoked, and the fleet owner
-- and everyone else keep their accounts. This is what rejecting a fleet does: no dashboard account is
-- deleted. The merchant comes from the caller, since a fleet created as a scope has no
-- dashboard person to read it from.
revokeAllOnFleet :: BeamFlow m r => Id DMerchant.Merchant -> Id DP.Person -> m ()
revokeAllOnFleet merchantId fleetOwnerId =
  -- Under the fleet's lock, as invites, accepts and revokes are, so that an offer or acceptance made at the same
  -- moment is not left active on a closed fleet.
  withFleetAssignmentsLocked merchantId fleetOwnerId.getId $ do
    held <- QPRA.findAllByScope DPRA.FLEET fleetOwnerId.getId merchantId
    QPRA.updateStatusByIds DPRA.REVOKED [a.id | a <- held, a.status /= DPRA.REVOKED]

-- | One change to a fleet's assignments at a time: every write that reads the fleet's assignments and then changes
-- them (invite, accept, revoke, closing the fleet) runs under this.
withFleetAssignmentsLocked :: BeamFlow m r => Id DMerchant.Merchant -> Text -> m a -> m a
withFleetAssignmentsLocked merchantId fleetId =
  Redis.withWaitAndLockRedis ("dsh:fleetAssignments:" <> merchantId.getId <> ":" <> fleetId) 10 50000
