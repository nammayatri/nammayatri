{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.PasskeyCredential where

import qualified Data.Text as T
import Data.Word (Word32)
import Domain.Types.PasskeyCredential
import Domain.Types.Person (Person)
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime)
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.PasskeyCredential as BeamPC

create :: BeamFlow m r => PasskeyCredential -> m ()
create = createWithKV

-- | Login lookup: credential ids are unique across all persons.
findByCredentialId :: BeamFlow m r => CredentialId -> m (Maybe PasskeyCredential)
findByCredentialId credentialId =
  findOneWithKV [Se.Is BeamPC.credentialId $ Se.Eq $ getCredentialId credentialId]

-- | All of a person's enrolled passkeys -- builds allowCredentials at login and the
-- "manage devices" list.
findAllByPersonId :: BeamFlow m r => Id Person -> m [PasskeyCredential]
findAllByPersonId personId =
  findAllWithKV [Se.Is BeamPC.personId $ Se.Eq $ getId personId]

-- | The per-assertion write (stays off the person row by design). Bumps the replay counter and
-- stamps last use.
updateCounterAndLastUsed :: BeamFlow m r => Id PasskeyCredential -> Word32 -> m ()
updateCounterAndLastUsed pkCredId signCounter = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamPC.signCounter (fromIntegral signCounter),
      Se.Set BeamPC.lastUsedAt (Just now)
    ]
    [Se.Is BeamPC.id $ Se.Eq $ getId pkCredId]

-- | Revoke a single device.
deleteById :: BeamFlow m r => Id PasskeyCredential -> m ()
deleteById pkCredId = deleteWithKV [Se.Is BeamPC.id $ Se.Eq $ getId pkCredId]

-- | Drop every passkey for a person -- used by the SUPER_ADMIN 2FA reset, mirroring how that path
-- clears Person.secretKey.
deleteAllByPersonId :: BeamFlow m r => Id Person -> m ()
deleteAllByPersonId personId = deleteWithKV [Se.Is BeamPC.personId $ Se.Eq $ getId personId]

instance FromTType' BeamPC.PasskeyCredential PasskeyCredential where
  fromTType' BeamPC.PasskeyCredentialT {..} =
    return $
      Just
        PasskeyCredential
          { id = Id id,
            personId = Id personId,
            credentialId = CredentialId credentialId,
            publicKey = CredentialPublicKey publicKey,
            signCounter = fromIntegral signCounter,
            -- Unknown/garbage transport strings are dropped rather than failing the read.
            transports = mapMaybe (readMaybe . T.unpack) transports,
            ..
          }

instance ToTType' BeamPC.PasskeyCredential PasskeyCredential where
  toTType' PasskeyCredential {..} =
    BeamPC.PasskeyCredentialT
      { id = getId id,
        personId = getId personId,
        credentialId = getCredentialId credentialId,
        publicKey = getCredentialPublicKey publicKey,
        signCounter = fromIntegral signCounter,
        transports = T.pack . show <$> transports,
        ..
      }
