{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.S2sApiKey where

import Domain.Types.S2sApiKey
import qualified Domain.Types.S2sClient as DS2SC
import Kernel.Beam.Functions
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Types.Id
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.S2sApiKey as BeamSK

create :: BeamFlow m r => S2sApiKey -> m ()
create = createWithKV

-- | Look up a key by the salted hash of the incoming raw key (UNIQUE db index on key_hash).
-- The caller checks enabled / expiresAt.
findByKeyHash :: BeamFlow m r => DbHash -> m (Maybe S2sApiKey)
findByKeyHash keyHash = findOneWithKV [Se.Is BeamSK.keyHash $ Se.Eq keyHash]

findById :: BeamFlow m r => Id S2sApiKey -> m (Maybe S2sApiKey)
findById keyId = findOneWithKV [Se.Is BeamSK.id $ Se.Eq $ getId keyId]

findAllByClientId :: BeamFlow m r => Id DS2SC.S2sClient -> m [S2sApiKey]
findAllByClientId s2sClientId = findAllWithKV [Se.Is BeamSK.s2sClientId $ Se.Eq $ getId s2sClientId]

setExpiry :: BeamFlow m r => Id S2sApiKey -> UTCTime -> m ()
setExpiry keyId expiry =
  updateWithKV
    [Se.Set BeamSK.expiresAt (Just expiry)]
    [Se.Is BeamSK.id $ Se.Eq $ getId keyId]

-- | Rotation: put a grace expiry on the client's other currently-live keys (enabled, no expiry) in
-- one update, excluding the freshly-issued key. Run after issueKey so the exclusion is by id.
setGraceExpiryForOtherLiveKeys :: BeamFlow m r => Id DS2SC.S2sClient -> Id S2sApiKey -> UTCTime -> m ()
setGraceExpiryForOtherLiveKeys clientId exceptKeyId expiry =
  updateWithKV
    [Se.Set BeamSK.expiresAt (Just expiry)]
    [ Se.Is BeamSK.s2sClientId $ Se.Eq $ getId clientId,
      Se.Is BeamSK.enabled $ Se.Eq True,
      Se.Is BeamSK.expiresAt $ Se.Eq Nothing,
      Se.Is BeamSK.id $ Se.Not $ Se.Eq $ getId exceptKeyId
    ]

setEnabled :: BeamFlow m r => Id S2sApiKey -> Bool -> m ()
setEnabled keyId isEnabled =
  updateWithKV
    [Se.Set BeamSK.enabled isEnabled]
    [Se.Is BeamSK.id $ Se.Eq $ getId keyId]

instance FromTType' BeamSK.S2sApiKey S2sApiKey where
  fromTType' BeamSK.S2sApiKeyT {..} =
    return $
      Just
        S2sApiKey
          { id = Id id,
            s2sClientId = Id s2sClientId,
            ..
          }

instance ToTType' BeamSK.S2sApiKey S2sApiKey where
  toTType' S2sApiKey {..} =
    BeamSK.S2sApiKeyT
      { id = getId id,
        s2sClientId = getId s2sClientId,
        ..
      }
