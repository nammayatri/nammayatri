-- | App encryption helpers.
--
-- 'EncryptedHashedWithFallback' and its readers/writers live here only as a
-- draft. Move the type, the hidden constructors, and the fallback helpers to
-- shared-kernel next to 'EncryptedHashedField' so rider, driver, and payment
-- share one definition.
--
-- This type is only for the migration window while the legacy decrypted
-- column still exists. After that column is dropped, switch the domain field
-- back to 'EncryptedHashed' / 'EncryptedHashedField' and read it with ordinary
-- 'decrypt'. Do not keep the fallback type after the old column is gone.
module Tools.Encryption
  ( module Reexport,
    -- helpers
    mkEncryptedItem,
    mkFieldEncrypted,
    mkFieldHash,
    -- Export the type without constructors. Callers must not match
    -- 'EncryptedHashedValue' / 'LegacyPlain'; leftover stays inside the value.
    EncryptedHashedWithFallback,
    EncryptedHashedWithFallbackField,
    -- ToTType / FromTType
    fromTTypeMbEncryptedHashedWithFallback,
    toTTypeMbEncryptedHashedWithFallback,
    fromTTypeEncryptedHashedWithFallback,
    toTTypeEncryptedHashedWithFallback,
    hashEncryptedHashedWithFallback,
    -- Lazy migration. Create queries must call 'forceEncrypt'.
    -- Update queries must call 'forceEncryptToTType' / 'forceEncryptToTTypeMb'.
    -- If skipped, toTType keeps leftover plaintext; data stays, the row just does not migrate.
    forceEncrypt,
    forceEncryptToTType,
    forceEncryptToTTypeMb,
    -- Domain
    decryptWithFallback,
    encryptWithFallback,
    encryptedHashedValueWithFallback,
    encryptedHashedValueFromFallback,
  )
where

import Kernel.External.Encryption as Reexport
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Utils.Common (MonadFlow, fromMaybeM)

----------------------------------------------------------------------------
-- Helpers
----------------------------------------------------------------------------

mkEncryptedItem :: Maybe Text -> Maybe DbHash -> Maybe (EncryptedHashed Text)
mkEncryptedItem fieldEncrypted fieldHash = do
  EncryptedHashed <$> (Encrypted <$> fieldEncrypted) <*> fieldHash

mkFieldEncrypted :: Maybe (EncryptedHashed Text) -> Maybe Text
mkFieldEncrypted item = item <&> unEncrypted . (.encrypted)

mkFieldHash :: Maybe (EncryptedHashed Text) -> Maybe DbHash
mkFieldHash item = item <&> (.hash)

----------------------------------------------------------------------------
-- ToTType / FromTType
----------------------------------------------------------------------------

-- | One domain value for three beam columns: encrypted+hash, or leftover
-- plaintext from the old column. Constructors are not exported.
-- Temporary: when the legacy decrypted column is removed, return to the
-- previous schema with 'EncryptedHashed'.
data EncryptedHashedWithFallback a
  = EncryptedHashedValue (EncryptedHashed a)
  | LegacyPlain a

-- | Same role as 'EncryptedHashedField': encrypted records hold the fallback
-- sum, decrypted records hold plaintext. Ordinary 'decrypt' stays undefined
-- on the fallback type; domain reads go through 'decryptWithFallback'.
type family EncryptedHashedWithFallbackField (e :: EncKind) (a :: Type) :: Type where
  EncryptedHashedWithFallbackField 'AsUnencrypted a = a
  EncryptedHashedWithFallbackField 'AsEncrypted a = EncryptedHashedWithFallback a

instance (ToJSON a, FromJSON a, DbHashable a) => EncryptedItem (EncryptedHashedWithFallback a) where
  type Unencrypted (EncryptedHashedWithFallback a) = (a, HashSalt)
  encryptItem value = EncryptedHashedValue <$> encryptItem value
  decryptItem (EncryptedHashedValue encrypted) = decryptItem encrypted
  decryptItem (LegacyPlain plain) = pure (plain, "")

-- | For FromTType' only. Builds the domain value from the three beam columns.
-- Encrypted+hash wins when both the new columns and leftover are present.
fromTTypeMbEncryptedHashedWithFallback ::
  Maybe Text ->
  Maybe DbHash ->
  Maybe Text ->
  Maybe (EncryptedHashedWithFallback Text)
fromTTypeMbEncryptedHashedWithFallback fieldEncrypted fieldHash fieldPlain =
  case mkEncryptedItem fieldEncrypted fieldHash of
    Just encrypted -> Just (EncryptedHashedValue encrypted)
    Nothing -> LegacyPlain <$> fieldPlain

-- | Strict domain field. Beam columns stay nullable while leftover exists.
--
-- This error stays unreachable while writes keep the toTType inverse:
-- the domain field is 'Text', so a row always stores one complete form.
-- Before rewrite leftover still holds the old value (it was NOT NULL).
-- After rewrite encrypted and hash are stored together and leftover is cleared.
-- 'toTTypeEncryptedHashedWithFallback' writes only those two forms.
-- All three columns empty, or a half pair with leftover already NULL, means
-- the row was written outside that inverse.
fromTTypeEncryptedHashedWithFallback ::
  MonadFlow m =>
  Maybe Text ->
  Maybe DbHash ->
  Maybe Text ->
  m (EncryptedHashedWithFallback Text)
fromTTypeEncryptedHashedWithFallback fieldEncrypted fieldHash fieldPlain =
  fromMaybeM (InternalError "encryptExisting field is missing") $
    fromTTypeMbEncryptedHashedWithFallback fieldEncrypted fieldHash fieldPlain

-- | For ToTType' only. Strict inverse of 'fromTTypeMbEncryptedHashedWithFallback'.
-- 'LegacyPlain' is written back to the old column, so a forgotten 'forceEncrypt'
-- does not drop the value.
-- Result is @(encrypted, hash, legacyPlain)@.
toTTypeMbEncryptedHashedWithFallback ::
  Maybe (EncryptedHashedWithFallback Text) ->
  (Maybe Text, Maybe DbHash, Maybe Text)
toTTypeMbEncryptedHashedWithFallback = maybe (Nothing, Nothing, Nothing) toTTypeEncryptedHashedWithFallback

-- | Strict inverse of 'fromTTypeEncryptedHashedWithFallback'.
toTTypeEncryptedHashedWithFallback ::
  EncryptedHashedWithFallback Text ->
  (Maybe Text, Maybe DbHash, Maybe Text)
toTTypeEncryptedHashedWithFallback = \case
  EncryptedHashedValue encrypted -> (Just (unEncrypted encrypted.encrypted), Just encrypted.hash, Nothing)
  LegacyPlain plain -> (Nothing, Nothing, Just plain)

-- | Hash is present only after the row has been rewritten.
hashEncryptedHashedWithFallback :: EncryptedHashedWithFallback a -> Maybe DbHash
hashEncryptedHashedWithFallback = \case
  EncryptedHashedValue encrypted -> Just encrypted.hash
  LegacyPlain _ -> Nothing

----------------------------------------------------------------------------
-- Lazy migration
----------------------------------------------------------------------------

-- | Lazy migration. Turns leftover plaintext into 'EncryptedHashedValue'.
-- Create queries must call this before 'createWithKV'. For a Maybe field use
-- 'mapM forceEncrypt'. If skipped, toTType keeps leftover plaintext; data
-- stays, the row just does not migrate.
forceEncrypt ::
  EncFlow m r =>
  EncryptedHashedWithFallback Text ->
  m (EncryptedHashedWithFallback Text)
forceEncrypt = \case
  EncryptedHashedValue encrypted -> pure (EncryptedHashedValue encrypted)
  LegacyPlain plain -> EncryptedHashedValue <$> encrypt plain

-- | Update queries must call this. Runs 'forceEncrypt', then writes the three
-- columns through 'toTTypeEncryptedHashedWithFallback'.
-- Result is @(encrypted, hash, legacyPlain)@.
forceEncryptToTType ::
  EncFlow m r =>
  EncryptedHashedWithFallback Text ->
  m (Maybe Text, Maybe DbHash, Maybe Text)
forceEncryptToTType field =
  toTTypeEncryptedHashedWithFallback <$> forceEncrypt field

-- | Update queries must call this for a Maybe field. Runs 'mapM forceEncrypt',
-- then writes the three columns through 'toTTypeMbEncryptedHashedWithFallback'.
-- Result is @(encrypted, hash, legacyPlain)@.
forceEncryptToTTypeMb ::
  EncFlow m r =>
  Maybe (EncryptedHashedWithFallback Text) ->
  m (Maybe Text, Maybe DbHash, Maybe Text)
forceEncryptToTTypeMb field =
  toTTypeMbEncryptedHashedWithFallback <$> mapM forceEncrypt field

----------------------------------------------------------------------------
-- Domain
----------------------------------------------------------------------------

-- | Domain read. Ordinary 'decrypt' is not defined on this type.
decryptWithFallback ::
  EncFlow m r =>
  EncryptedHashedWithFallback Text ->
  m Text
decryptWithFallback = \case
  EncryptedHashedValue encrypted -> decrypt encrypted
  LegacyPlain plain -> pure plain

-- | Domain write. Always stores the encrypted version, never leftover plaintext.
-- 'LegacyPlain' appears only after fromTType of an unmigrated row.
encryptWithFallback ::
  EncFlow m r =>
  Text ->
  m (EncryptedHashedWithFallback Text)
encryptWithFallback plain = encryptedHashedValueWithFallback <$> encrypt plain

-- | Lift an already encrypted value. Constructors stay hidden, so a caller
-- that encrypted once for another table can reuse that value here.
encryptedHashedValueWithFallback ::
  EncryptedHashed Text ->
  EncryptedHashedWithFallback Text
encryptedHashedValueWithFallback = EncryptedHashedValue

-- | Inverse of 'encryptedHashedValueWithFallback'. Safe to store on a table
-- that still uses 'EncryptedHashed': leftover plaintext is encrypted first.
-- A pure unwrap would be unsafe, because 'LegacyPlain' has no ciphertext.
encryptedHashedValueFromFallback ::
  EncFlow m r =>
  EncryptedHashedWithFallback Text ->
  m (EncryptedHashed Text)
encryptedHashedValueFromFallback = \case
  EncryptedHashedValue encrypted -> pure encrypted
  LegacyPlain plain -> encrypt plain
