module Storage.Queries.EShramRegistrationExtra where

import Domain.Types.EShramRegistration
import qualified Domain.Types.Person as DP
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.EShramRegistration as Beam
import Storage.Queries.OrphanInstances.EShramRegistration ()

-- Extra code goes here --

findLatestByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> m (Maybe EShramRegistration)
findLatestByDriverId driverId =
  listToMaybe <$> findAllWithOptionsKV [Se.Is Beam.driverId $ Se.Eq driverId.getId] (Se.Desc Beam.createdAt) (Just 1) Nothing
