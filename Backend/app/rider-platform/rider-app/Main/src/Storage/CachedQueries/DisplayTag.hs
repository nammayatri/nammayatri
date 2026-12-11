module Storage.CachedQueries.DisplayTag
  ( findAllByMerchantOperatingCityIdAndEntityType,
    clearCache,
  )
where

import qualified Domain.Types.DisplayTag as Domain
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id (Id, getId)
import Kernel.Utils.Common
import qualified Storage.Queries.DisplayTag as Queries

findAllByMerchantOperatingCityIdAndEntityType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Domain.DisplayTagEntityType ->
  m [Domain.DisplayTag]
findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType = do
  let cacheKey = makeKey merchantOperatingCityId entityType
  IM.withInMemCache [cacheKey] 300 $
    Hedis.safeGet cacheKey >>= \case
      Just displayTags -> pure displayTags
      Nothing -> do
        displayTags <- Queries.findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType
        expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
        Hedis.setExp cacheKey displayTags expTime
        pure displayTags

clearCache :: (MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Domain.DisplayTagEntityType -> m ()
clearCache merchantOperatingCityId entityType = do
  let cacheKey = makeKey merchantOperatingCityId entityType
  Hedis.runInMultiCloudRedisWrite $ Hedis.del cacheKey
  IM.refreshInMem cacheKey

makeKey :: Id DMOC.MerchantOperatingCity -> Domain.DisplayTagEntityType -> Text
makeKey merchantOperatingCityId entityType = "CachedQueries:DisplayTag:MerchantOperatingCityId-" <> getId merchantOperatingCityId <> ":EntityType-" <> show entityType
