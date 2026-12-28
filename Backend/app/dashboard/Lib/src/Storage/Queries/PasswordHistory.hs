{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.PasswordHistory where

import Domain.Types.PasswordHistory
import qualified Domain.Types.Person as DP
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Sequelize as Se
import Storage.Beam.BeamFlow
import qualified Storage.Beam.PasswordHistory as BeamPH
import Storage.Beam.SchemaInstances ()

create :: BeamFlow m r => PasswordHistory -> m ()
create = createWithKV

findRecentByPersonId :: BeamFlow m r => Id DP.Person -> Int -> m [PasswordHistory]
findRecentByPersonId personId n =
  findAllWithOptionsKV
    [Se.Is BeamPH.personId $ Se.Eq $ getId personId]
    (Se.Desc BeamPH.createdAt)
    (Just n)
    Nothing

instance FromTType' BeamPH.PasswordHistory PasswordHistory where
  fromTType' BeamPH.PasswordHistoryT {..} =
    return $
      Just
        PasswordHistory
          { id = Id id,
            personId = Id personId,
            ..
          }

instance ToTType' BeamPH.PasswordHistory PasswordHistory where
  toTType' PasswordHistory {..} =
    BeamPH.PasswordHistoryT
      { id = getId id,
        personId = getId personId,
        ..
      }
