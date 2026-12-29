module Storage.CachedQueries.VehicleSeatLayoutMappingExtra where

import Domain.Types.VehicleSeatLayoutMapping
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Utils.Common
import qualified Storage.Queries.VehicleSeatLayoutMapping as Queries

fiveDaysTTL :: Int
fiveDaysTTL = 5 * 24 * 60 * 60 -- 432000 seconds

-- | Kept short, as a mapping added straight in the DB only shows up once this expires.
notFoundTTL :: Int
notFoundTTL = 10 * 60

makeKey :: Text -> Text -> Text
makeKey vehicleNo gtfsId =
  "CachedQueries:VehicleSeatLayoutMapping:VehicleNo-" <> vehicleNo <> ":GtfsId-" <> gtfsId

-- | Most vehicles have no mapping, so "no mapping" is cached too (as null). Anything that writes a mapping must call
-- 'invalidateCache', creates included.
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
          Hedis.setExp key val $ if isJust val then fiveDaysTTL else notFoundTTL
          return val

invalidateCache :: (CacheFlow m r) => Text -> Text -> m ()
invalidateCache vehicleNo gtfsId =
  Hedis.del (makeKey vehicleNo gtfsId)
