{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.S2sClient where

import qualified Domain.Types.Person.Type as DP
import Domain.Types.S2sClient
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime)
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.S2sClient as BeamSC

create :: BeamFlow m r => S2sClient -> m ()
create = createWithKV

findById :: BeamFlow m r => Id S2sClient -> m (Maybe S2sClient)
findById s2sClientId = findOneWithKV [Se.Is BeamSC.id $ Se.Eq $ getId s2sClientId]

findByPersonId :: BeamFlow m r => Id DP.Person -> m (Maybe S2sClient)
findByPersonId personId = findOneWithKV [Se.Is BeamSC.personId $ Se.Eq $ getId personId]

-- | Bounded on purpose: the admin list scans the table, so cap it rather than
-- return an unbounded result if the client count ever grows. Newest first.
findAll :: BeamFlow m r => m [S2sClient]
findAll =
  findAllWithOptionsKV
    [Se.Is BeamSC.id $ Se.Not $ Se.Eq ""]
    (Se.Desc BeamSC.createdAt)
    (Just 1000)
    Nothing

updateAllowedIps :: BeamFlow m r => Id S2sClient -> [Text] -> m ()
updateAllowedIps s2sClientId ips = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamSC.allowedIps ips,
      Se.Set BeamSC.updatedAt now
    ]
    [Se.Is BeamSC.id $ Se.Eq $ getId s2sClientId]

setEnabled :: BeamFlow m r => Id S2sClient -> Bool -> m ()
setEnabled s2sClientId isEnabled = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamSC.enabled isEnabled,
      Se.Set BeamSC.updatedAt now
    ]
    [Se.Is BeamSC.id $ Se.Eq $ getId s2sClientId]

-- | Enable/disable the client of a service account by its person (a KV secondary key), in one
-- update with no prior read. Used to cascade an admin password reset / person delete.
setEnabledByPersonId :: BeamFlow m r => Id DP.Person -> Bool -> m ()
setEnabledByPersonId personId isEnabled = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamSC.enabled isEnabled,
      Se.Set BeamSC.updatedAt now
    ]
    [Se.Is BeamSC.personId $ Se.Eq $ getId personId]

instance FromTType' BeamSC.S2sClient S2sClient where
  fromTType' BeamSC.S2sClientT {..} =
    return $
      Just
        S2sClient
          { id = Id id,
            personId = Id personId,
            ..
          }

instance ToTType' BeamSC.S2sClient S2sClient where
  toTType' S2sClient {..} =
    BeamSC.S2sClientT
      { id = getId id,
        personId = getId personId,
        ..
      }
