{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.PersonRoleAssignment where

import qualified Database.Beam as B
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.Role as DRole
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime, throwError)
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.Common as SBC
import qualified Storage.Beam.PersonRoleAssignment as BeamPRA
import Storage.CachedQueries.AuthKeys (bumpPersons)

-- | Every write here retires the fleet scope cache of the people whose assignments it touches, after writing
-- ('Storage.CachedQueries.AuthKeys'). A write named by assignment ids reads whose rows they are first.
create :: BeamFlow m r => DPRA.PersonRoleAssignment -> m ()
create assignment = do
  createWithKV assignment
  bumpPersons [assignment.personId]

-- | Many assignments in one INSERT, as one statement: all of them are written or none is.
createMany :: BeamFlow m r => [DPRA.PersonRoleAssignment] -> m ()
createMany [] = pure ()
createMany assignments = do
  dbConf <- getMasterBeamConfig
  result <-
    L.runTransaction dbConf $
      L.insertRows $ B.insert (SBC.personRoleAssignment SBC.atlasDB) (B.insertValues (map toTType' assignments))
  case result of
    Left err -> throwError $ InternalError $ "person_role_assignment createMany failed: " <> show err
    Right _ -> pure ()
  bumpPersons (map (.personId) assignments)

-- | The people whose assignments a write by ids touches.
personsOf :: BeamFlow m r => [Id DPRA.PersonRoleAssignment] -> m [Id DP.Person]
personsOf [] = pure []
personsOf assignmentIds = map (.personId) <$> findAllWithKV [Se.Is BeamPRA.id $ Se.In $ getId <$> assignmentIds]

-- | Every assignment a person has, whatever its status.
findAllByPersonId :: BeamFlow m r => Id DP.Person -> m [DPRA.PersonRoleAssignment]
findAllByPersonId personId =
  findAllWithKV [Se.Is BeamPRA.personId $ Se.Eq $ getId personId]

-- | Every assignment of the given people, whatever its status, in one IN (...) query.
findAllByPersonIds :: BeamFlow m r => [Id DP.Person] -> m [DPRA.PersonRoleAssignment]
findAllByPersonIds [] = pure []
findAllByPersonIds personIds =
  findAllWithKV [Se.Is BeamPRA.personId $ Se.In $ getId <$> personIds]

-- | Move many assignments to another role, keeping their scope and status.
updateRoleIdByIds :: BeamFlow m r => Id DRole.Role -> [Id DPRA.PersonRoleAssignment] -> m ()
updateRoleIdByIds _ [] = pure ()
updateRoleIdByIds roleId assignmentIds = do
  persons <- personsOf assignmentIds
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamPRA.roleId (getId roleId), Se.Set BeamPRA.updatedAt now]
    [Se.Is BeamPRA.id $ Se.In $ getId <$> assignmentIds]
  bumpPersons persons

-- | What a person may act on right now in a merchant: only ACTIVE assignments grant access.
findAllActiveByPersonIdAndMerchantId :: BeamFlow m r => Id DP.Person -> Id DMerchant.Merchant -> m [DPRA.PersonRoleAssignment]
findAllActiveByPersonIdAndMerchantId personId merchantId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.personId $ Se.Eq $ getId personId,
          Se.Is BeamPRA.merchantId $ Se.Eq $ getId merchantId,
          Se.Is BeamPRA.status $ Se.Eq DPRA.ACTIVE
        ]
    ]

-- | Every assignment of a merchant, whatever its status: what the fleet scope backfill checks its candidates against,
-- read once instead of once per candidate.
findAllByMerchantId :: BeamFlow m r => Id DMerchant.Merchant -> m [DPRA.PersonRoleAssignment]
findAllByMerchantId merchantId =
  findAllWithKV [Se.Is BeamPRA.merchantId $ Se.Eq $ getId merchantId]

-- | The assignment a person already holds for a role on a scope, if any.
findByPersonRoleScope ::
  BeamFlow m r =>
  Id DP.Person ->
  Id DRole.Role ->
  DPRA.ScopeType ->
  Text ->
  Id DMerchant.Merchant ->
  m (Maybe DPRA.PersonRoleAssignment)
findByPersonRoleScope personId roleId scopeType scopeId merchantId =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamPRA.personId $ Se.Eq $ getId personId,
          Se.Is BeamPRA.roleId $ Se.Eq $ getId roleId,
          Se.Is BeamPRA.scopeType $ Se.Eq scopeType,
          Se.Is BeamPRA.scopeId $ Se.Eq scopeId,
          Se.Is BeamPRA.merchantId $ Se.Eq $ getId merchantId
        ]
    ]

-- | Everyone's active assignments of one role.
findAllActiveByRoleId :: BeamFlow m r => Id DRole.Role -> m [DPRA.PersonRoleAssignment]
findAllActiveByRoleId roleId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.roleId $ Se.Eq $ getId roleId,
          Se.Is BeamPRA.status $ Se.Eq DPRA.ACTIVE
        ]
    ]

-- | Everyone's assignments of one role that still count: active, or offered and waiting for an answer.
findAllOpenByRoleId :: BeamFlow m r => Id DRole.Role -> m [DPRA.PersonRoleAssignment]
findAllOpenByRoleId roleId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.roleId $ Se.Eq $ getId roleId,
          Se.Is BeamPRA.status $ Se.In [DPRA.ACTIVE, DPRA.INVITED]
        ]
    ]

-- | Move an assignment to another role, keeping its scope and status.
updateRoleId :: BeamFlow m r => Id DPRA.PersonRoleAssignment -> Id DRole.Role -> m ()
updateRoleId assignmentId roleId = do
  persons <- personsOf [assignmentId]
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamPRA.roleId (getId roleId), Se.Set BeamPRA.updatedAt now]
    [Se.Is BeamPRA.id $ Se.Eq $ getId assignmentId]
  bumpPersons persons

findById :: BeamFlow m r => Id DPRA.PersonRoleAssignment -> m (Maybe DPRA.PersonRoleAssignment)
findById assignmentId = findOneWithKV [Se.Is BeamPRA.id $ Se.Eq $ getId assignmentId]

-- | Everyone who holds, or was offered, a role on a scope, whatever the status. For a fleet this is its admins.
findAllByScope :: BeamFlow m r => DPRA.ScopeType -> Text -> Id DMerchant.Merchant -> m [DPRA.PersonRoleAssignment]
findAllByScope scopeType scopeId merchantId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.scopeType $ Se.Eq scopeType,
          Se.Is BeamPRA.scopeId $ Se.Eq scopeId,
          Se.Is BeamPRA.merchantId $ Se.Eq $ getId merchantId
        ]
    ]

-- | 'findAllByScope' on every merchant. A fleet id belongs to one merchant, so for a fleet this is the same
-- rows; it is how a caller whose session names no merchant finds the fleet's merchant.
findAllByScopeAnyMerchant :: BeamFlow m r => DPRA.ScopeType -> Text -> m [DPRA.PersonRoleAssignment]
findAllByScopeAnyMerchant scopeType scopeId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.scopeType $ Se.Eq scopeType,
          Se.Is BeamPRA.scopeId $ Se.Eq scopeId
        ]
    ]

-- | A person's assignments of one scope kind, whatever their status. The sync compares these with
-- what the person's role and city access say they should hold.
findAllByPersonIdAndScopeType :: BeamFlow m r => Id DP.Person -> DPRA.ScopeType -> m [DPRA.PersonRoleAssignment]
findAllByPersonIdAndScopeType personId scopeType =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamPRA.personId $ Se.Eq $ getId personId,
          Se.Is BeamPRA.scopeType $ Se.Eq scopeType
        ]
    ]

updateStatus :: BeamFlow m r => DPRA.AssignmentStatus -> Id DPRA.PersonRoleAssignment -> m ()
updateStatus status assignmentId = do
  persons <- personsOf [assignmentId]
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamPRA.status status, Se.Set BeamPRA.updatedAt now]
    [Se.Is BeamPRA.id $ Se.Eq $ getId assignmentId]
  bumpPersons persons

updateStatusByIds :: BeamFlow m r => DPRA.AssignmentStatus -> [Id DPRA.PersonRoleAssignment] -> m ()
updateStatusByIds _ [] = pure ()
updateStatusByIds status assignmentIds = do
  persons <- personsOf assignmentIds
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamPRA.status status, Se.Set BeamPRA.updatedAt now]
    [Se.Is BeamPRA.id $ Se.In $ getId <$> assignmentIds]
  bumpPersons persons

-- | Revoke rows the sync manages. A row an admin granted by hand since the sync read it is left as it is: the
-- grant made in between wins over the sync's older read.
revokeSyncedByIds :: BeamFlow m r => [Id DPRA.PersonRoleAssignment] -> m ()
revokeSyncedByIds [] = pure ()
revokeSyncedByIds assignmentIds = do
  persons <- personsOf assignmentIds
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamPRA.status DPRA.REVOKED, Se.Set BeamPRA.updatedAt now]
    [ Se.And
        [ Se.Is BeamPRA.id $ Se.In $ getId <$> assignmentIds,
          Se.Is BeamPRA.manuallyGranted $ Se.Eq False
        ]
    ]
  bumpPersons persons

-- | Make a row active as a role an admin granted by hand.
grantManually :: BeamFlow m r => Id DP.Person -> Id DPRA.PersonRoleAssignment -> m ()
grantManually grantedBy assignmentId = do
  persons <- personsOf [assignmentId]
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamPRA.status DPRA.ACTIVE,
      Se.Set BeamPRA.manuallyGranted True,
      Se.Set BeamPRA.grantedBy (Just $ getId grantedBy),
      Se.Set BeamPRA.updatedAt now
    ]
    [Se.Is BeamPRA.id $ Se.Eq $ getId assignmentId]
  bumpPersons persons

-- | Offer a revoked row again, only while it is still revoked. A person has one row per role and scope, so a later
-- offer has to reuse it. It is a new offer, so it takes the new inviter, handover and time.
offerAgain :: BeamFlow m r => DPRA.PersonRoleAssignment -> m ()
offerAgain offer = do
  updateOneWithKV
    [ Se.Set BeamPRA.status offer.status,
      Se.Set BeamPRA.grantedBy (getId <$> offer.grantedBy),
      Se.Set BeamPRA.handoverFrom (getId <$> offer.handoverFrom),
      Se.Set BeamPRA.manuallyGranted offer.manuallyGranted,
      Se.Set BeamPRA.createdAt offer.createdAt,
      Se.Set BeamPRA.updatedAt offer.updatedAt
    ]
    [ Se.And
        [ Se.Is BeamPRA.id $ Se.Eq $ getId offer.id,
          Se.Is BeamPRA.status $ Se.Eq DPRA.REVOKED
        ]
    ]
  bumpPersons [offer.personId]

-- | Bring rows back for the sync. Whatever they were before, they are the sync's to manage from here on. Only a row
-- that is still not active is touched: one an admin made active by hand since the sync read it stays a manual grant.
reactivateAsSynced :: BeamFlow m r => [Id DPRA.PersonRoleAssignment] -> m ()
reactivateAsSynced [] = pure ()
reactivateAsSynced assignmentIds = do
  persons <- personsOf assignmentIds
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamPRA.status DPRA.ACTIVE, Se.Set BeamPRA.manuallyGranted False, Se.Set BeamPRA.updatedAt now]
    [ Se.And
        [ Se.Is BeamPRA.id $ Se.In $ getId <$> assignmentIds,
          Se.Is BeamPRA.status $ Se.In [DPRA.INVITED, DPRA.REVOKED]
        ]
    ]
  bumpPersons persons

-- | Make an offer active, only while it is still waiting for an answer, so that one taken back at the same
-- moment stays taken back.
activateIfInvited :: BeamFlow m r => Id DPRA.PersonRoleAssignment -> m ()
activateIfInvited assignmentId = do
  persons <- personsOf [assignmentId]
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamPRA.status DPRA.ACTIVE, Se.Set BeamPRA.updatedAt now]
    [ Se.And
        [ Se.Is BeamPRA.id $ Se.Eq $ getId assignmentId,
          Se.Is BeamPRA.status $ Se.Eq DPRA.INVITED
        ]
    ]
  bumpPersons persons

-- | Remove a departing person's assignments before the person row is deleted
-- (person_role_assignment.person_id is a NOT NULL FK to person).
deleteAllByPersonId :: BeamFlow m r => Id DP.Person -> m ()
deleteAllByPersonId personId = do
  deleteWithKV [Se.Is BeamPRA.personId $ Se.Eq $ getId personId]
  bumpPersons [personId]

instance FromTType' BeamPRA.PersonRoleAssignment DPRA.PersonRoleAssignment where
  fromTType' BeamPRA.PersonRoleAssignmentT {..} =
    return $
      Just
        DPRA.PersonRoleAssignment
          { id = Id id,
            personId = Id personId,
            roleId = Id roleId,
            merchantId = Id merchantId,
            grantedBy = Id <$> grantedBy,
            handoverFrom = Id <$> handoverFrom,
            ..
          }

instance ToTType' BeamPRA.PersonRoleAssignment DPRA.PersonRoleAssignment where
  toTType' DPRA.PersonRoleAssignment {..} =
    BeamPRA.PersonRoleAssignmentT
      { id = getId id,
        personId = getId personId,
        roleId = getId roleId,
        merchantId = getId merchantId,
        grantedBy = getId <$> grantedBy,
        handoverFrom = getId <$> handoverFrom,
        ..
      }
