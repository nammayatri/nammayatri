module Storage.Queries.CancellationReasonTemplateCurrent (findAllCurrent) where

import qualified Domain.Types.CancellationReasonTemplate as DT
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Storage.Queries.CancellationReasonTemplate as Q

-- | Every template row of a city, each re-read by primary key: a concluded Config Pilot change lands
-- through KV, so a listing straight from the DB would bring back the row the change replaced.
findAllCurrent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id MerchantOperatingCity -> m [DT.CancellationReasonTemplate]
findAllCurrent merchantOperatingCityId = do
  rows <- Q.findAllByMerchantOperatingCityId merchantOperatingCityId
  catMaybes <$> mapM (Q.findByPrimaryKey . (.id)) rows
