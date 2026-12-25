{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Toll.Storage.CachedQueries.Toll
  ( findAllTollsByMerchantOperatingCity,
    makeTollsKeyByMerchantOperatingCityId,
    clearCache,
  )
where

import Kernel.Beam.Functions (runInMasterDb)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Utils.Common (CacheConfig (..), CacheFlow, getCurrentTimestamp)
import Toll.Domain.Types.Toll
import Toll.Storage.BeamFlow (BeamFlow)
import qualified Toll.Storage.Queries.Toll as Queries

-- | merchantOpCityId is passed as Text so this module is consumable from any app
--   without importing the per-app MerchantOperatingCity domain type. Uses the shared
--   @BeamFlow@ constraint which carries the @HasSchemaName TollT@ requirement that
--   each app satisfies via the orphan instance in @Storage.Beam.Toll@.

-- Every city list key embeds the city's cache version, and a toll write bumps
-- the version instead of deleting keys. Deleting could not win against a lookup
-- that read storage just before the write and SET its result just after the
-- delete: that stale entry then lived for configsExpTime. A late SET now lands
-- under the old version, which nobody reads any more. Lookups must read the
-- version BEFORE storage, and writers bump it only AFTER their writes. Old
-- keys are never deleted; they expire with their TTL.
--
-- Toll writes stay frozen for the deploy that introduces this cache, so old
-- pods can keep serving the unversioned city-list key until they are gone.
getCacheVersion :: Hedis.HedisFlow m r => Text -> m Integer
getCacheVersion merchantOpCityId = Hedis.withCrossAppRedis $ do
  let key = makeCacheVersionKey merchantOpCityId
  Hedis.safeGet key >>= \case
    Just version -> pure version
    Nothing -> do
      nowMs <- round <$> getCurrentTimestamp
      void $ Hedis.setNx key (nowMs :: Integer)
      fromMaybe nowMs <$> Hedis.safeGet key

-- Hedis.incr updates only the cluster, and INCR is atomic so a later bump
-- cannot be overwritten by an earlier read-then-set. During Redis migration,
-- safeGet can fall back to standalone, so the bump then deletes the standalone
-- version key. A fallback miss re-seeds the version and reads storage, instead
-- of serving the city list cached under the old version.
bumpCacheVersion :: Hedis.HedisFlow m r => Text -> m ()
bumpCacheVersion merchantOpCityId = Hedis.runInMultiCloudRedisWrite $
  Hedis.withCrossAppRedis $ do
    let key = makeCacheVersionKey merchantOpCityId
    nowMs <- round <$> getCurrentTimestamp
    void $ Hedis.setNx key (nowMs :: Integer)
    void $ Hedis.incr key
    migrating <- asks (.hedisMigrationStage)
    when migrating $ Hedis.delStandalone [key]

makeCacheVersionKey :: Text -> Text
makeCacheVersionKey merchantOpCityId = "CachedQueries:Toll:CacheVersion:MerchantOpCityId-" <> merchantOpCityId

findAllTollsByMerchantOperatingCity :: BeamFlow m r => Text -> m [Toll]
findAllTollsByMerchantOperatingCity merchantOpCityId = do
  version <- getCacheVersion merchantOpCityId
  Hedis.withCrossAppRedis (Hedis.safeGet $ makeTollsKeyByMerchantOperatingCityId version merchantOpCityId) >>= \case
    Just cached -> pure cached
    Nothing -> do
      tolls <- runInMasterDb (Queries.findAllTollsByMerchantOperatingCity (Just merchantOpCityId))
      cacheAllTollsByMerchantOperatingCity version merchantOpCityId tolls
      pure tolls

cacheAllTollsByMerchantOperatingCity :: (CacheFlow m r) => Integer -> Text -> [Toll] -> m ()
cacheAllTollsByMerchantOperatingCity version merchantOpCityId tolls = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  Hedis.withCrossAppRedis $ Hedis.setExp (makeTollsKeyByMerchantOperatingCityId version merchantOpCityId) tolls expTime

makeTollsKeyByMerchantOperatingCityId :: Integer -> Text -> Text
makeTollsKeyByMerchantOperatingCityId version merchantOpCityId =
  "CachedQueries:Toll:MerchantOpCityId-" <> merchantOpCityId <> ":V-" <> show version

clearCache :: Hedis.HedisFlow m r => Text -> m ()
clearCache = bumpCacheVersion
