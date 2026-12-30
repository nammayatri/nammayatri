module Storage.Queries.DriverGovtSchemeExtra where

import Domain.Types.DriverGovtScheme
import Kernel.Beam.Functions
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.DriverGovtScheme as Beam
import Storage.Queries.OrphanInstances.DriverGovtScheme ()

-- Extra code goes here --

findAllByUanHash :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> m [DriverGovtScheme]
findAllByUanHash uanHash = findAllWithKV [Se.Is Beam.uanNumberHash $ Se.Eq $ Just uanHash]
