{-# OPTIONS_GHC -Wno-deprecations #-}

module Storage.CachedQueries.DocumentOnboardingFlowConfig
  ( findAllByMerchantOpCityId,
    clearCache,
  )
where

import Domain.Types.DocumentOnboardingFlowConfig
import Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.DocumentOnboardingFlowConfig as Queries

findAllByMerchantOpCityId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> m [DocumentOnboardingFlowConfig]
findAllByMerchantOpCityId merchantOpCityId =
  Hedis.safeGet (makeMerchantOpCityIdKey merchantOpCityId) >>= \case
    Just flows -> pure flows
    Nothing -> do
      flows <- Queries.findAllByMerchantOpCityId Nothing Nothing merchantOpCityId
      expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
      Hedis.setExp (makeMerchantOpCityIdKey merchantOpCityId) flows expTime
      pure flows

clearCache :: CacheFlow m r => Id MerchantOperatingCity -> m ()
clearCache = Hedis.del . makeMerchantOpCityIdKey

makeMerchantOpCityIdKey :: Id MerchantOperatingCity -> Text
makeMerchantOpCityIdKey merchantOpCityId = "driver-offer:CachedQueries:DocumentOnboardingFlowConfig:MerchantOpCityId-" <> merchantOpCityId.getId
