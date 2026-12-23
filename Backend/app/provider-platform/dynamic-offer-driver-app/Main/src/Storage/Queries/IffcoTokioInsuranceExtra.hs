module Storage.Queries.IffcoTokioInsuranceExtra where

import qualified Domain.Types.IffcoTokioInsurance
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.IffcoTokioInsurance as Beam
import Storage.Queries.OrphanInstances.IffcoTokioInsurance ()

-- Extra code goes here --

-- | Find the most recent insurance entry for a driver, sorted newest first
findLatestByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id Domain.Types.Person.Person ->
  m (Maybe Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance)
findLatestByDriverId (Id driverId) = do
  results <- findAllWithKVAndConditionalDB [Se.Is Beam.driverId $ Se.Eq driverId] (Just (Se.Desc Beam.createdAt))
  pure $ listToMaybe results
