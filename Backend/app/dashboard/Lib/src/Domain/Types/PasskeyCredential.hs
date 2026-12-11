{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Domain.Types.PasskeyCredential where

import Data.Word (Word32)
import qualified Domain.Types.Person.Type as DP
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import Kernel.Types.Id

-- | A WebAuthn/FIDO2 credential enrolled by a dashboard person for passkey login
-- (TwoFaMode PASSKEY). One person may enrol several -- e.g. a phone platform authenticator
-- (Face ID / fingerprint) and a desktop one -- so these live in their own table rather than on
-- the person row (contrast the single TOTP Person.secretKey). The per-login signCounter is
-- rewritten on every assertion, which is a second reason to keep it off the hot person row.
data PasskeyCredential = PasskeyCredential
  { id :: Id PasskeyCredential,
    personId :: Id DP.Person,
    -- | The WebAuthn credential id (raw bytes, base64url-encoded). Unique across all persons; the
    -- login assertion is matched against it.
    credentialId :: CredentialId,
    -- | The COSE-encoded public key (base64url). Not secret, so stored in the clear.
    publicKey :: CredentialPublicKey,
    -- | WebAuthn signature counter (spec'd as a 32-bit unsigned int). Must be strictly greater than
    -- the stored value on each assertion, else the credential is treated as cloned.
    signCounter :: Word32,
    -- | Transport hints reported at registration; replayed in allowCredentials so the browser
    -- offers the right authenticator.
    transports :: [AuthenticatorTransport],
    -- | Optional user-facing label ("iPhone", "Work laptop").
    deviceName :: Maybe Text,
    -- | Optional authenticator model id (AAGUID), display only.
    aaguid :: Maybe Text,
    createdAt :: UTCTime,
    lastUsedAt :: Maybe UTCTime
  }
  deriving (Generic, Show)

-- | WebAuthn credential id, base64url-encoded. A newtype so it can't be confused with the
-- base64url public key (both are just Text on the wire and in the column).
newtype CredentialId = CredentialId {getCredentialId :: Text}
  deriving stock (Generic)
  deriving newtype (Show, Eq, Ord, FromJSON, ToJSON, ToSchema)

-- | COSE public key, base64url-encoded.
newtype CredentialPublicKey = CredentialPublicKey {getCredentialPublicKey :: Text}
  deriving stock (Generic)
  deriving newtype (Show, Eq, Ord, FromJSON, ToJSON, ToSchema)

-- | The WebAuthn AuthenticatorTransport enum (a closed set per the spec). Persisted by its
-- constructor name; see Storage.Beam.PasskeyCredential for the [Text] column bridge.
data AuthenticatorTransport = USB | NFC | BLE | INTERNAL | HYBRID
  deriving (Show, Read, Eq, Ord, Generic, FromJSON, ToJSON, ToSchema)

$(mkBeamInstancesForEnum ''AuthenticatorTransport)
