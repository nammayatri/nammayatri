module Storage.Queries.DriverPreferenceLockExtra where

import qualified Domain.Types.DriverPreferenceLock as DPL
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.DriverPreferenceLock as Beam
import Storage.Queries.DriverPreferenceLock ()

-- | The lock rows of these lockers (fleet owner ids and campaign ids), through the KV key on lockerId.
findAllByLockerIds :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Text] -> m [DPL.DriverPreferenceLock]
findAllByLockerIds lockerIds = findAllWithKV [Se.Is Beam.lockerId $ Se.In lockerIds]
