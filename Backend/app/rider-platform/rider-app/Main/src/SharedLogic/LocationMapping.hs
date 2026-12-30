{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.LocationMapping where

import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant (Merchant)
import Domain.Types.MerchantOperatingCity
import EulerHS.Prelude (whenNothingM_)
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.OneShotAssignTimer (StepTimer)
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM

buildPickUpLocationMapping :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m DLM.LocationMapping
buildPickUpLocationMapping locationId entityId tag merchantId merchantOperatingCityId = do
  id <- generateGUID
  let order = 0
  now <- getCurrentTime
  let version = QLM.latestTag
      createdAt = now
      updatedAt = now
  QLM.updatePastMappingVersions entityId order
  return DLM.LocationMapping {..}

buildDropLocationMapping :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m DLM.LocationMapping
buildDropLocationMapping locationId entityId tag merchantId merchantOperatingCityId = do
  id <- generateGUID
  prevOrder <- QLM.maxOrderByEntity entityId
  let order = prevOrder + 1
  now <- getCurrentTime
  let version = QLM.latestTag
      createdAt = now
      updatedAt = now
  QLM.updatePastMappingVersions entityId order
  return DLM.LocationMapping {..}

buildLocationMapping' :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> Int -> m DLM.LocationMapping
buildLocationMapping' locationId entityId tag merchantId merchantOperatingCityId order = do
  id <- generateGUID
  now <- getCurrentTime
  let version = QLM.latestTag
      createdAt = now
      updatedAt = now
  QLM.updatePastMappingVersions entityId order
  return DLM.LocationMapping {..}

buildStopsLocationMapping :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [DL.Location] -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m [DLM.LocationMapping]
buildStopsLocationMapping locations entityId tag merchantId merchantOperatingCityId = do
  let order = 1
  mapM (\(location, order') -> buildStopLocationMapping location entityId tag merchantId merchantOperatingCityId order') $ zip locations [order ..]

buildStopLocationMapping :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> Int -> m DLM.LocationMapping
buildStopLocationMapping location entityId tag merchantId merchantOperatingCityId order = do
  id <- generateGUID
  now <- getCurrentTime
  let version = QLM.latestTag
      createdAt = now
      updatedAt = now
      locationId = location.id
  QLM.updatePastMappingVersions entityId order
  return DLM.LocationMapping {..}

buildFreshLocationMappings :: MonadFlow m => Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> [Id DL.Location] -> m [DLM.LocationMapping]
buildFreshLocationMappings entityId tag merchantId merchantOperatingCityId locationIds = do
  now <- getCurrentTime
  forM (zip locationIds [0 ..]) $ \(locationId, order) -> do
    id <- generateGUID
    let version = QLM.latestTag
        createdAt = now
        updatedAt = now
    pure DLM.LocationMapping {..}

-- | Saves the pickup, stops and drop of a booking or ride that is being created: their mappings at orders 0, 1..n
-- and n + 1, and any location that is not saved yet. The entity's id must be new, because this does not look for
-- older mappings to retire. To change the locations of an existing entity, use the builders above.
createLocationsForNewEntity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => StepTimer m -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> DL.Location -> [DL.Location] -> Maybe DL.Location -> m ()
createLocationsForNewEntity timer entityId tag merchantId merchantOperatingCityId pickup stops mbDrop = do
  let namedLocations = [("pickup", pickup)] <> map ("stops",) stops <> map ("drop",) (maybeToList mbDrop)
  mappings <- buildFreshLocationMappings entityId tag merchantId merchantOperatingCityId $ map ((.id) . snd) namedLocations
  forM_ (zip namedLocations mappings) $ \((name, location), mapping) -> do
    timer (name <> ".saveMapping") $ QLM.create mapping
    whenNothingM_ (timer (name <> ".findLocation") $ QL.findById location.id) $
      timer (name <> ".saveLocation") $ QL.create location

-- | Makes an entity's stop mappings exactly these stops at orders 1..n, with the drop after them: a mapping
-- already at its order is kept, a new one is written (retiring the old one at that order), and orders not
-- used are retired. Safe to repeat.
syncStopMappings' :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> [Id DL.Location] -> Id DL.Location -> m ()
syncStopMappings' entityId tag merchantId merchantOperatingCityId stopIds dropId = do
  -- The drop stays at the highest order the entity has used, even when there are fewer stops now: code that
  -- writes a new drop (a destination edit) puts it at that order, counting retired mappings too, and anything
  -- left below it would read as a stop.
  maxOrder <- QLM.maxOrderByEntity entityId
  let stops = zip stopIds [1 ..] <> [(dropId, max (length stopIds + 1) maxOrder)]
  currentMappings <- QLM.getLatestStopsByEntityId' entityId
  forM_ stops $ \(locationId, order) ->
    unless (any (\mapping -> mapping.order == order && mapping.locationId == locationId) currentMappings) $
      buildLocationMapping' locationId entityId tag merchantId merchantOperatingCityId order >>= QLM.create
  forM_ (filter (\mapping -> mapping.order `notElem` map snd stops) currentMappings) $ \mapping ->
    QLM.updatePastMappingVersions entityId mapping.order

-- | Whether two points are the same spot (coordinates equal up to float noise), e.g. a stop the BPP sent back
-- and the location it came from.
isSameSpot :: (HasField "lat" a Double, HasField "lon" a Double, HasField "lat" b Double, HasField "lon" b Double) => a -> b -> Bool
isSameSpot a b = abs (a.lat - b.lat) < 1.0e-6 && abs (a.lon - b.lon) < 1.0e-6
