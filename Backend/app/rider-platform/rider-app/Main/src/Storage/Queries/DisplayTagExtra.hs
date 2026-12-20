module Storage.Queries.DisplayTagExtra where

import qualified Domain.Types.DisplayTag as DDT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.DisplayTag as Beam
import Storage.Queries.OrphanInstances.DisplayTag ()

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m [DDT.DisplayTag]
findAllByMerchantOperatingCityId merchantOperatingCityId =
  findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (getId merchantOperatingCityId)]

findAllCurrent ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m [DDT.DisplayTag]
findAllCurrent merchantOperatingCityId = do
  rows <- findAllByMerchantOperatingCityId merchantOperatingCityId
  forM rows $ \row -> fromMaybe row <$> findOneWithKV [Se.Is Beam.id $ Se.Eq (getId row.id)]
