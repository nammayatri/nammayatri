{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.PasskeyCredential where

import qualified Data.Time as Time
import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude

-- | Beam row for atlas_dashboard.passkey_credential. The strongly-typed domain fields
-- (Id, CredentialId, CredentialPublicKey, Word32, [AuthenticatorTransport]) are stored here as
-- their wire-level primitives and bridged in Storage.Queries.PasskeyCredential:
--   credentialId / publicKey : base64url Text
--   signCounter              : Int (domain Word32; Postgres bigint)
--   transports               : [Text] of constructor names (domain [AuthenticatorTransport])
data PasskeyCredentialT f = PasskeyCredentialT
  { id :: B.C f Text,
    personId :: B.C f Text,
    credentialId :: B.C f Text,
    publicKey :: B.C f Text,
    signCounter :: B.C f Int,
    transports :: B.C f [Text],
    deviceName :: B.C f (Maybe Text),
    aaguid :: B.C f (Maybe Text),
    createdAt :: B.C f Time.UTCTime,
    lastUsedAt :: B.C f (Maybe Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PasskeyCredentialT where
  data PrimaryKey PasskeyCredentialT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type PasskeyCredential = PasskeyCredentialT Identity

$(enableKVPG ''PasskeyCredentialT ['id] [])

$(mkTableInstancesGenericSchema ''PasskeyCredentialT "passkey_credential")
