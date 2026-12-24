{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Roles where

import Dashboard.Common
import Data.List (nub)
import qualified Domain.Action.Dashboard.AssignmentSync as AssignSync
import qualified Domain.Types.Person.Type as Fields
import qualified Domain.Types.PersonRoleAssignment as DPRA
import Domain.Types.Role
import qualified Domain.Types.Role as DRole
import Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.Validation
import Storage.Beam.BeamFlow (BeamFlow)
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonRoleAssignment as QPRA
import qualified Storage.Queries.Role as QRole
import Tools.Auth.Dashboard
import Tools.Error (RoleError (..))

data CreateRoleReq = CreateRoleReq
  { name :: Text,
    dashboardAccessType :: Maybe DashboardAccessType,
    description :: Text,
    isBppSyncNeeded :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ListRoleRes = ListRoleRes
  { list :: [RoleAPIEntity],
    summary :: Summary
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype DisableRoleReq = DisableRoleReq
  { replacementRoleId :: Id DRole.Role
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

createRole ::
  BeamFlow m r =>
  TokenInfo ->
  CreateRoleReq ->
  m DRole.RoleAPIEntity
createRole _ req = do
  runRequestValidation validateCreateRoleReq req
  mbExistingRole <- QRole.findByName req.name
  whenJust mbExistingRole $ \_ -> throwError (RoleNameExists req.name)
  role <- buildRole req
  QRole.create role
  pure $ DRole.mkRoleAPIEntity role

-- Validate input fields
validateCreateRoleReq :: Validate CreateRoleReq
validateCreateRoleReq CreateRoleReq {..} =
  sequenceA_
    [ validateField "name" name $ MinLength 3 `And` MaxLength 50 `And` P.inputName,
      validateField "description" description $ MinLength 3 `And` P.inputName
    ]

buildRole ::
  MonadFlow m =>
  CreateRoleReq ->
  m DRole.Role
buildRole req = do
  uid <- generateGUID
  now <- getCurrentTime
  pure
    DRole.Role
      { id = uid,
        name = req.name,
        dashboardAccessType = fromMaybe DRole.DASHBOARD_USER req.dashboardAccessType,
        description = req.description,
        accessibleRoles = [],
        isBppSyncNeeded = req.isBppSyncNeeded,
        isDisabled = Just False,
        twoFaMode = DRole.AUTHENTICATOR_APP,
        createdAt = now,
        updatedAt = now
      }

-- Soft-disable a role: migrate its users to a replacement role (which must share
-- the same dashboardAccessType), wipe the disabled role's access-matrix rows, then
-- flag it disabled. The role row itself is retained (never hard-deleted).
disableRole ::
  BeamFlow m r =>
  TokenInfo ->
  Id DRole.Role ->
  DisableRoleReq ->
  m APISuccess
disableRole _ roleId req = do
  when (roleId == req.replacementRoleId) $
    throwError (InvalidRequest "Replacement role must be different from the role being disabled")
  roleToDisable <- QRole.findById roleId >>= fromMaybeM (RoleDoesNotExist roleId.getId)
  replacementRole <- QRole.findById req.replacementRoleId >>= fromMaybeM (RoleDoesNotExist req.replacementRoleId.getId)
  unless (roleToDisable.dashboardAccessType == replacementRole.dashboardAccessType) $
    throwError RoleAccessTypeMismatch
  persons <- QP.findAllByRole roleId
  QP.updatePersonsRole (map (.id) persons) replacementRole
  AssignSync.syncPersonsAssignments (map (.id) persons)
  -- What others hold on the disabled role through assignments (a fleet role, a role granted on a city) moves to the
  -- replacement as well, keeping its scope and status, so a disabled role grants nothing. Where the person already
  -- holds the replacement on that scope, that row stays: it is made to count as the moved one did, and the old row
  -- is revoked.
  open <- QPRA.findAllOpenByRoleId roleId
  onReplacement <- filter ((== replacementRole.id) . (.roleId)) <$> QPRA.findAllByPersonIds (nub (map (.personId) open))
  let sameScope a b = a.personId == b.personId && a.scopeType == b.scopeType && a.scopeId == b.scopeId && a.merchantId == b.merchantId
      paired = [(assignment, find (sameScope assignment) onReplacement) | assignment <- open]
      -- The replacement row takes the moved row's status when that counts for more.
      raiseTo status =
        [ existing.id
          | (assignment, Just existing) <- paired,
            assignment.status == status,
            existing.status == DPRA.REVOKED || (existing.status == DPRA.INVITED && assignment.status == DPRA.ACTIVE)
        ]
  QPRA.updateRoleIdByIds replacementRole.id [assignment.id | (assignment, Nothing) <- paired]
  QPRA.updateStatusByIds DPRA.ACTIVE (raiseTo DPRA.ACTIVE)
  QPRA.updateStatusByIds DPRA.INVITED (raiseTo DPRA.INVITED)
  QPRA.updateStatusByIds DPRA.REVOKED [assignment.id | (assignment, Just _) <- paired]
  QRole.markRoleAsDisabled roleId
  pure Success

listRoles ::
  ( BeamFlow m r,
    EncFlow m r
  ) =>
  TokenInfo ->
  Maybe Text ->
  Maybe Integer ->
  Maybe Integer ->
  m ListRoleRes
listRoles _ mbSearchString mbLimit mbOffset = do
  personAndRoleList <- B.runInReplica $ QRole.findAllWithLimitOffset mbLimit mbOffset mbSearchString
  res <- forM personAndRoleList $ \role -> do
    pure $ mkRoleAPIEntity role
  let count = length res
  let summary = Summary {totalCount = 10000, count}
  pure $ ListRoleRes {list = res, summary = summary}

-- Single API that scopes by the viewer's tier:
--   DASHBOARD_ADMIN → delegate to the existing paginated `listRoles`; no per-admin
--                     accessible_roles maintenance (avoids the array growing forever)
--   anyone else     → only the role ids listed in viewer.accessibleRoles
listRolesV2 ::
  ( BeamFlow m r,
    EncFlow m r
  ) =>
  TokenInfo ->
  Maybe Text ->
  Maybe Integer ->
  Maybe Integer ->
  m ListRoleRes
listRolesV2 tokenInfo mbSearchString mbLimit mbOffset = do
  person <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonDoesNotExist tokenInfo.personId.getId)
  viewer <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  case viewer.dashboardAccessType of
    DRole.DASHBOARD_ADMIN -> listRoles tokenInfo mbSearchString mbLimit mbOffset
    _ -> do
      roleList <-
        B.runInReplica $
          QRole.findAllWithLimitOffsetByIds mbLimit mbOffset mbSearchString viewer.accessibleRoles
      let res = map mkRoleAPIEntity roleList
          count = length res
      pure $ ListRoleRes {list = res, summary = Summary {totalCount = 10000, count = count}}
