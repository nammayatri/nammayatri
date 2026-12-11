module Storage.Queries.DriverPreferenceLockExtra where

import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.DriverPreferenceLock as Beam
import Storage.Queries.DriverPreferenceLock ()

findAllByCityId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id MerchantOperatingCity -> m [DPL.DriverPreferenceLock]
findAllByCityId cityId = findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq cityId.getId]
