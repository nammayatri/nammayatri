{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.RegistrationToken where

import qualified Data.UUID as UUID
import Database.Beam.Postgres (Postgres)
import Domain.Types.Person
import Domain.Types.RegistrationToken
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Beckn.City (City (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.RegistrationToken as BeamRT
import Storage.CachedQueries.AuthKeys (bumpPersons)

-- | One token per person: the token is identity-only, so it is addressed by
-- token string or by person id. The former per-(merchant,city) lookups and
-- deletes are gone -- scope lives in merchant_access, not on the token.
--
-- Every update or delete here retires the auth cache of the people whose session rows it touches, after writing
-- ('Storage.CachedQueries.AuthKeys'). A write named by token or id reads whose row it is first. A create retires
-- nothing: a session that is not there yet is never cached.
create :: BeamFlow m r => RegistrationToken -> m ()
create = createWithKV

-- | The people whose session rows a write by token touches.
personsOfToken :: BeamFlow m r => RegToken -> m [Id Person]
personsOfToken token = map (.personId) <$> findAllWithKV [Se.Is BeamRT.token $ Se.Eq token]

findByToken :: BeamFlow m r => RegToken -> m (Maybe RegistrationToken)
findByToken token =
  findOneWithKV [Se.Is BeamRT.token $ Se.Eq token]

markOtpSession :: BeamFlow m r => RegToken -> m ()
markOtpSession token = do
  persons <- personsOfToken token
  updateOneWithKV
    [Se.Set BeamRT.isOtpSession True]
    [Se.Is BeamRT.token $ Se.Eq token]
  bumpPersons persons

updateSelectedFleetIds :: BeamFlow m r => RegToken -> Maybe [Text] -> m ()
updateSelectedFleetIds token fleetIds = do
  persons <- personsOfToken token
  updateOneWithKV
    [Se.Set BeamRT.selectedFleetIds fleetIds]
    [Se.Is BeamRT.token $ Se.Eq token]
  bumpPersons persons

findAllByPersonId :: BeamFlow m r => Id Person -> m [RegistrationToken]
findAllByPersonId personId =
  findAllWithKV [Se.Is BeamRT.personId $ Se.Eq $ getId personId]

findAllByPersonIds :: BeamFlow m r => [Id Person] -> m [RegistrationToken]
findAllByPersonIds [] = pure []
findAllByPersonIds personIds =
  findAllWithKV [Se.Is BeamRT.personId $ Se.In $ getId <$> personIds]

deleteAllByPersonId :: BeamFlow m r => Id Person -> m ()
deleteAllByPersonId personId = do
  deleteWithKV [Se.Is BeamRT.personId $ Se.Eq $ getId personId]
  bumpPersons [personId]

findAllBySessionId :: BeamFlow m r => Id DashboardSession -> m [RegistrationToken]
findAllBySessionId = findAllWithKV . inSession

deleteAllBySessionId :: BeamFlow m r => Id DashboardSession -> m ()
deleteAllBySessionId sessionId = do
  persons <- map (.personId) <$> findAllBySessionId sessionId
  deleteWithKV $ inSession sessionId
  bumpPersons persons

-- | A row minted before session rotation has no session id: it is the session its own id names.
inSession :: Id DashboardSession -> [Se.Clause Postgres BeamRT.RegistrationTokenT]
inSession (Id sessionId) = [Se.Or [Se.Is BeamRT.sessionId $ Se.Eq $ Just sessionId, Se.Is BeamRT.id $ Se.Eq sessionId]]

deleteByToken :: BeamFlow m r => RegToken -> m ()
deleteByToken token = do
  persons <- personsOfToken token
  deleteWithKV [Se.Is BeamRT.token $ Se.Eq token]
  bumpPersons persons

deleteAllByPersonIds :: BeamFlow m r => [Id Person] -> m ()
deleteAllByPersonIds [] = pure ()
deleteAllByPersonIds personIds = do
  deleteWithKV [Se.Is BeamRT.personId $ Se.In $ getId <$> personIds]
  bumpPersons personIds

updateEnabledStatusByPersonId :: BeamFlow m r => Id Person -> Bool -> m ()
updateEnabledStatusByPersonId personId enabled = do
  updateWithKV
    [Se.Set BeamRT.enabled enabled]
    [Se.Is BeamRT.personId $ Se.Eq $ getId personId]
  bumpPersons [personId]

deleteById :: BeamFlow m r => Id RegistrationToken -> m ()
deleteById registrationTokenId = do
  persons <- map (.personId) <$> findAllWithKV [Se.Is BeamRT.id $ Se.Eq $ getId registrationTokenId]
  deleteWithKV [Se.Is BeamRT.id $ Se.Eq $ getId registrationTokenId]
  bumpPersons persons

instance FromTType' BeamRT.RegistrationToken RegistrationToken where
  fromTType' BeamRT.RegistrationTokenT {..} = do
    -- Legacy merchantId / operatingCity columns are intentionally ignored: the
    -- token is identity-only and no longer carries scope.
    return $
      Just
        RegistrationToken
          { id = Id id,
            personId = Id personId,
            -- Only ever written by toTType' below, so a value that doesn't parse can't occur.
            deviceId = deviceId >>= UUID.fromText,
            -- A row minted before session rotation is a session of its own.
            sessionId = Id $ fromMaybe id sessionId,
            sessionStartedAt = fromMaybe createdAt sessionStartedAt,
            ..
          }

instance ToTType' BeamRT.RegistrationToken RegistrationToken where
  toTType' RegistrationToken {..} =
    BeamRT.RegistrationTokenT
      { id = getId id,
        token = token,
        personId = getId personId,
        createdAt = createdAt,
        enabled = enabled,
        -- Lowercase, so the same browser matches across logins.
        deviceId = UUID.toText <$> deviceId,
        deviceName = deviceName,
        userAgent = userAgent,
        isOtpSession = isOtpSession,
        selectedFleetIds = selectedFleetIds,
        sessionId = Just $ getId sessionId,
        sessionStartedAt = Just sessionStartedAt,
        -- Backward-compat sentinels so pre-refactor pods can still deserialize
        -- these columns (they expect NOT NULL) while both binaries coexist
        -- during a rolling deploy. Always @Just@ -- never Nothing/NULL -- or the
        -- old pods crash on read. Empty merchant id + "AnyCity" round-trip on
        -- both the KV (JSON) and Postgres (read) paths of the old code.
        merchantId = Just "",
        operatingCity = Just (City "AnyCity")
      }
