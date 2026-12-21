module Tools.Encryption
  ( module Reexport,
    mkEncryptedItem,
    mkFieldEncrypted,
    mkFieldHash,
    decryptWithDefault,
    encryptWithDefault,
  )
where

import Kernel.External.Encryption as Reexport
import Kernel.Prelude

mkEncryptedItem :: Maybe Text -> Maybe DbHash -> Maybe (EncryptedHashed Text)
mkEncryptedItem fieldEncrypted fieldHash = do
  EncryptedHashed <$> (Encrypted <$> fieldEncrypted) <*> fieldHash

mkFieldEncrypted :: Maybe (EncryptedHashed Text) -> Maybe Text
mkFieldEncrypted item = item <&> unEncrypted . (.encrypted)

mkFieldHash :: Maybe (EncryptedHashed Text) -> Maybe DbHash
mkFieldHash item = item <&> (.hash)

decryptWithDefault :: EncFlow m r => Maybe (EncryptedHashed Text) -> Maybe Text -> m (Maybe Text)
decryptWithDefault mbFieldEncrypted fieldDefaultDec = case mbFieldEncrypted of
  Just fieldEncrypted -> Just <$> decrypt fieldEncrypted
  Nothing -> pure fieldDefaultDec

encryptWithDefault :: EncFlow m r => Maybe (EncryptedHashed Text) -> Maybe Text -> m (Maybe (EncryptedHashed Text))
encryptWithDefault mbFieldEncrypted fieldDefaultDec = case mbFieldEncrypted of
  Just fieldEncrypted -> pure (Just fieldEncrypted)
  Nothing -> forM fieldDefaultDec encrypt
