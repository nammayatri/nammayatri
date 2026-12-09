module Storage.CachedQueries.DisplayTag
  ( findAllByMerchantOperatingCityIdAndEntityType,
    cacheAllByMerchantOperatingCityIdAndEntityType,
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

cacheAllByMerchantOperatingCityIdAndEntityType :: (MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Domain.DisplayTagEntityType -> [Domain.DisplayTag] -> m ()
cacheAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType displayTags = do
  let cacheKey = makeKey merchantOperatingCityId entityType
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  Hedis.runInMultiCloudRedisWrite $ Hedis.setExp cacheKey displayTags expTime
  IM.refreshInMem cacheKey

makeKey :: Id DMOC.MerchantOperatingCity -> Domain.DisplayTagEntityType -> Text
makeKey merchantOperatingCityId entityType = "CachedQueries:DisplayTag:MerchantOperatingCityId-" <> getId merchantOperatingCityId <> ":EntityType-" <> show entityType
