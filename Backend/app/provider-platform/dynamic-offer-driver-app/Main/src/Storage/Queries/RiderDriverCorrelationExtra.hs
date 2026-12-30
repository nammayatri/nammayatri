module Storage.Queries.RiderDriverCorrelationExtra where

import Domain.Types.Person (Person)
import Domain.Types.RiderDetails (RiderDetails)
import Domain.Types.RiderDriverCorrelation
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.RiderDriverCorrelation as Beam
import Storage.Queries.OrphanInstances.RiderDriverCorrelation ()

-- Extra code goes here --

-- | One rider's correlations with the given drivers, one primary-key read per driver.
-- (driverId, riderDetailId) is a composite primary key, which 'findAllWithKVInBatch' rejects.
findAllByRiderIdAndDriverIds ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id RiderDetails ->
  [Id Person] ->
  m [RiderDriverCorrelation]
findAllByRiderIdAndDriverIds riderDetailId driverIds = catMaybes <$> mapM findOne driverIds
  where
    findOne driverId =
      findOneWithKV
        [ Se.And
            [ Se.Is Beam.riderDetailId $ Se.Eq (getId riderDetailId),
              Se.Is Beam.driverId $ Se.Eq (getId driverId)
            ]
        ]
