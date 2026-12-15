{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.CachedQueries.FareProductSnapshot
  ( FareProductSnapshot (..),
    isInMemEnabled,
    getFareProductSnapshot,
    unboundedForVariants,
    unboundedForArea,
    unboundedByVariantArea,
    boundedByVariantArea,
  )
where

import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import Domain.Types.FareProduct
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Kernel.Prelude
import qualified Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.CacheFlow (InMemEnv (..))
import Kernel.Types.Id
import qualified Kernel.Types.TimeBound as TB
import Kernel.Utils.Common (CacheFlow, Seconds)
import qualified Lib.Types.SpecialLocation as SL
import qualified Storage.CachedQueries.FareProduct as QFareProduct
import qualified Storage.Queries.FareProductExtra as Queries

-- | The enabled fare products of one city, as of one fare-product cache version.
--
-- Every fare-product lookup of a search or a quote is a filter over this set, so a pod holds it in
-- memory and a lookup costs one GET of the cache version ('QFareProduct.getCacheVersion') instead
-- of one Redis GET per product. The in-memory entry is keyed by the version, so a bump by a
-- fare-product writer ('QFareProduct.bumpCacheVersion') makes the next lookup on every pod
-- miss and load the set again: no cross-pod invalidation is needed, and a pod serves an old set
-- no longer than the Redis-only path serves an old key. The version is read before the set, as
-- 'QFareProduct.getCacheVersion' requires.
newtype FareProductSnapshot = FareProductSnapshot {fareProducts :: [FareProduct]}

-- | Only reclaims the entries of old versions: an entry is immutable, its key holds the version.
snapshotTtl :: Seconds
snapshotTtl = 300

-- | Whether this pod keeps snapshots in memory. Without it every 'getFareProductSnapshot' reads and
-- decodes the whole city from Redis.
isInMemEnabled :: CacheFlow m r => m Bool
isInMemEnabled = asks (.inMemEnv.enableInMem)

getFareProductSnapshot :: (CacheFlow m r, Esq.EsqDBFlow m r) => Id MerchantOperatingCity -> m FareProductSnapshot
getFareProductSnapshot merchantOpCityId = do
  version <- QFareProduct.getCacheVersion merchantOpCityId
  fareProducts <-
    IM.withInMemCache ["driver-offer:FareProductSnapshot:MerchantOpCityId-" <> getId merchantOpCityId, "Version-" <> show version] snapshotTtl $
      QFareProduct.findAllFareProductByMerchantOpCityIdAtVersion version merchantOpCityId
  pure FareProductSnapshot {fareProducts}

----------------------------------------------------------------------------------------------------------------------------------------------------------------
-- The lookups below are the filters 'Storage.Queries.FareProduct' / 'FareProductExtra' run in the
-- DB (city and enabled are those of the snapshot), and with the same city-agnostic fallback as the
-- Redis-backed readers in 'Storage.CachedQueries.FareProduct'.

isUnbounded :: FareProduct -> Bool
isUnbounded fp = case fp.timeBounds of
  TB.Unbounded -> True
  _ -> False

inScope :: [SearchSource] -> SL.Area -> FareProduct -> Bool
inScope searchSources area fp = fp.area == area && fp.searchSource `elem` searchSources

-- | A trip category with a city that has no match is looked up again without the city.
withCityAgnosticFallback :: (DTC.TripCategory -> [a]) -> DTC.TripCategory -> [a]
withCityAgnosticFallback lookupFor tripCategory =
  case lookupFor tripCategory of
    [] | Queries.isInterCityWithCity tripCategory -> lookupFor (Queries.removeCityFromTripCategory tripCategory)
    found -> found

-- | 'QFareProduct.findAllUnboundedFareProductForVariants'
unboundedForVariants :: [SearchSource] -> DTC.TripCategory -> SL.Area -> FareProductSnapshot -> [FareProduct]
unboundedForVariants searchSources tripCategory area snapshot =
  withCityAgnosticFallback (\tc -> filter (\fp -> inScope searchSources area fp && fp.tripCategory == tc && isUnbounded fp) snapshot.fareProducts) tripCategory

-- | 'QFareProduct.findAllUnboundedFareProductForArea': every trip category of the area.
unboundedForArea :: [SearchSource] -> SL.Area -> FareProductSnapshot -> [FareProduct]
unboundedForArea searchSources area snapshot =
  filter (\fp -> inScope searchSources area fp && isUnbounded fp) snapshot.fareProducts

-- | 'QFareProduct.findUnboundedByMerchantVariantArea'
unboundedByVariantArea :: [SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> FareProductSnapshot -> Maybe FareProduct
unboundedByVariantArea searchSources tripCategory serviceTier area snapshot =
  listToMaybe $ withCityAgnosticFallback (\tc -> filter (\fp -> inScope searchSources area fp && fp.tripCategory == tc && fp.vehicleServiceTier == serviceTier && isUnbounded fp) snapshot.fareProducts) tripCategory

-- | 'QFareProduct.findAllBoundedByMerchantVariantArea'
boundedByVariantArea :: [SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> FareProductSnapshot -> [FareProduct]
boundedByVariantArea searchSources tripCategory serviceTier area snapshot =
  withCityAgnosticFallback (\tc -> filter (\fp -> inScope searchSources area fp && fp.tripCategory == tc && fp.vehicleServiceTier == serviceTier && not (isUnbounded fp)) snapshot.fareProducts) tripCategory
