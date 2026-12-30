module Storage.CachedQueries.VehicleSeatLayoutMappingExtra where

import Domain.Types.VehicleSeatLayoutMapping
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Utils.Common
import qualified Storage.Queries.VehicleSeatLayoutMapping as Queries

fiveDaysTTL :: Int
fiveDaysTTL = 5 * 24 * 60 * 60 -- 432000 seconds

-- | Mappings are only written through the dashboard API, which updates this cache. One added straight in the DB
-- shows up once this expires.
notFoundTTL :: Int
notFoundTTL = 24 * 60 * 60

makeKey :: Text -> Text -> Text
makeKey vehicleNo gtfsId =
  "CachedQueries:VehicleSeatLayoutMapping:VehicleNo-" <> vehicleNo <> ":GtfsId-" <> gtfsId

-- | Most vehicles have no mapping, so "no mapping" is cached too (as null). It is only set when the key is absent, so
-- a lookup that raced with a create can't hide the new mapping. Creates must call 'cacheMapping', updates and deletes
-- 'invalidateCache'.
findByVehicleNoAndGtfsIdCached ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  Text ->
  m (Maybe VehicleSeatLayoutMapping)
findByVehicleNoAndGtfsIdCached vehicleNo gtfsId =
  let key = makeKey vehicleNo gtfsId
   in Hedis.safeGet key >>= \case
        Just cached -> return cached
        Nothing -> do
          val <- Queries.findByVehicleNoAndGtfsId vehicleNo gtfsId
          case val of
            Just mapping -> cacheMapping mapping
            Nothing -> void . withTryCatch "cacheNoSeatLayoutMapping" $ Hedis.setNxExpire key notFoundTTL val
          return val

cacheMapping :: (CacheFlow m r) => VehicleSeatLayoutMapping -> m ()
cacheMapping mapping =
  Hedis.setExp (makeKey mapping.vehicleNo mapping.gtfsId) mapping fiveDaysTTL

invalidateCache :: (CacheFlow m r) => Text -> Text -> m ()
invalidateCache vehicleNo gtfsId =
  Hedis.del (makeKey vehicleNo gtfsId)
