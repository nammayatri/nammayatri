{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Yudhishthira.Storage.CachedQueries.AppDynamicLogicElement where

import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Utils.Common (CacheConfig (..))
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Yudhishthira.Storage.Queries.AppDynamicLogicElement as Queries
import qualified Lib.Yudhishthira.Types
import qualified Lib.Yudhishthira.Types.AppDynamicLogicElement

findByDomain :: (BeamFlow.BeamFlow m r) => (Lib.Yudhishthira.Types.LogicDomain -> m ([Lib.Yudhishthira.Types.AppDynamicLogicElement.AppDynamicLogicElement]))
findByDomain domain = do
  Hedis.withCrossAppRedis (Hedis.safeGet $ domainCacheKey domain)
    >>= ( \case
            Just a -> if null a then fetchAndCase else pure a
            Nothing -> fetchAndCase
        )
  where
    fetchAndCase =
      ( \dataToBeCached -> do
          expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
          Hedis.withCrossAppRedis $ Hedis.setExp (domainCacheKey domain) dataToBeCached expTime
      )
        /=<< Queries.findByDomain domain

findByDomainAndVersion ::
  (BeamFlow.BeamFlow m r) =>
  (Lib.Yudhishthira.Types.LogicDomain -> Kernel.Prelude.Int -> m ([Lib.Yudhishthira.Types.AppDynamicLogicElement.AppDynamicLogicElement]))
findByDomainAndVersion domain version =
  -- A (domain, version) rule set is immutable: every dashboard update writes a new version
  -- (latest + 1), it never edits an existing one. The list is large (the dynamic pricing rules
  -- are >100KB of JSON) and callers ask for it once per service tier, so without this each
  -- search fetched and decoded it from Redis on every tier. The short TTL only bounds how
  -- long an empty result (version not written yet) can be remembered.
  IM.withInMemCache ["AppDynamicLogicElement", show domain, show version] 60 $ do
    Hedis.withCrossAppRedis (Hedis.safeGet $ domainAndVersionCacheKey domain version)
      >>= ( \case
              Just a -> if null a then fetchAndCase else pure a
              Nothing -> fetchAndCase
          )
  where
    fetchAndCase =
      ( \dataToBeCached -> do
          expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
          Hedis.withCrossAppRedis $ Hedis.setExp (domainAndVersionCacheKey domain version) dataToBeCached expTime
      )
        /=<< Queries.findByDomainAndVersion Nothing Nothing domain version

clearCache :: BeamFlow.BeamFlow m r => Lib.Yudhishthira.Types.LogicDomain -> m ()
clearCache domain =
  Hedis.runInMultiCloudRedisWrite $ Hedis.withCrossAppRedis $ Hedis.del $ domainCacheKey domain

clearCacheByDomainAndVersion :: BeamFlow.BeamFlow m r => Lib.Yudhishthira.Types.LogicDomain -> Kernel.Prelude.Int -> m ()
clearCacheByDomainAndVersion domain version =
  Hedis.runInMultiCloudRedisWrite $ Hedis.withCrossAppRedis $ Hedis.del $ domainAndVersionCacheKey domain version

createMany :: (BeamFlow.BeamFlow m r) => [Lib.Yudhishthira.Types.AppDynamicLogicElement.AppDynamicLogicElement] -> m ()
createMany = Queries.createMany

create :: BeamFlow.BeamFlow m r => Lib.Yudhishthira.Types.AppDynamicLogicElement.AppDynamicLogicElement -> m ()
create = Queries.create

-- Cache key functions
domainCacheKey :: Lib.Yudhishthira.Types.LogicDomain -> Text
domainCacheKey domain = "yudhishthira-CachedQueries:AppDynamicLogicElement:" <> ":Domain-" <> show domain

domainAndVersionCacheKey :: Lib.Yudhishthira.Types.LogicDomain -> Kernel.Prelude.Int -> Text
domainAndVersionCacheKey domain version = "yudhishthira-CachedQueries:AppDynamicLogicElement:" <> ":Domain-" <> show domain <> ":Version-" <> show version
