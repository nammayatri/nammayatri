{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.RecurringTripLegExtra where

import Domain.Types.RecurringTripLeg
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.RecurringTripLeg as Beam
import Storage.Queries.OrphanInstances.RecurringTripLeg ()

-- | A leg the rider no longer travels (its direction left out of their commute).
deleteById :: (MonadFlow m, EsqDBFlow m r) => Id RecurringTripLeg -> m ()
deleteById (Id legId) = deleteWithKV [Se.Is Beam.id $ Se.Eq legId]
