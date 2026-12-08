{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.LocationMapping where

import qualified Data.List as List
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant (Merchant)
import Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.LocationMapping as QLM

buildPickUpLocationMapping :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m DLM.LocationMapping
buildPickUpLocationMapping locationId entityId tag merchantId merchantOperatingCityId = do
  id <- generateGUID
  let order = 0
  now <- getCurrentTime
  let version = QLM.latestTag
      createdAt = now
      updatedAt = now
  QLM.updatePastMappingVersions entityId order
  return DLM.LocationMapping {..}

buildDropLocationMapping :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m DLM.LocationMapping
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

buildLocationMapping' :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DL.Location -> Text -> DLM.LocationMappingTags -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> Int -> m DLM.LocationMapping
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
  mapM (\(location, order') -> buildStopLocationMapping location entityId tag merchantId merchantOperatingCityId order') (zip locations [order ..])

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

-- | The requested stops without the ones the BAP sent only because it hadn't heard yet that the driver reached
-- them: those are the last reached stops, in the order reached, at the start of its list. The longest such run
-- is dropped; a reached spot anywhere else in the list is a new stop and is kept.
dropStaleReachedStops :: (a -> a -> Bool) -> [a] -> [a] -> [a]
dropStaleReachedStops sameSpot reached requested =
  fromMaybe requested . listToMaybe $
    [ rest
      | n <- [length reached, length reached - 1 .. 1],
        let (stale, rest) = List.splitAt n requested,
        length stale == n && and (zipWith sameSpot stale (List.drop (length reached - n) reached))
    ]

-- | The stops a ride gets when the driver accepts a stop change: the stops reached by now, then the request's
-- stops still to reach. The request was priced at the fare preview, so a stop the driver reached while
-- answering is still in it as a stop to reach, with a new location: it's taken out (by 'dropStaleReachedStops')
-- and the reached one, which keeps its location and so its stop record, stays. A reached stop the rider removed
-- stays too: it has happened.
stopsOnAccept ::
  -- | Same stop (same location).
  (a -> a -> Bool) ->
  -- | Same spot.
  (a -> a -> Bool) ->
  -- | The ride's reached stops, in the order reached.
  [a] ->
  -- | The request's stops.
  [a] ->
  [a]
stopsOnAccept sameStop sameSpot reached requested =
  reached <> dropStaleReachedStops sameSpot reached (filter (\stop -> not (any (sameStop stop) reached)) requested)

-- | The merchant_overlay keys of a stop change, named as stored. UPDATE_STOPS_FCM is the general one.
data StopChangeOverlayKey
  = UPDATE_STOPS_FCM
  | UPDATE_STOPS_FCM_STOP_ADDED
  | UPDATE_STOPS_FCM_TWO_STOPS_ADDED
  | UPDATE_STOPS_FCM_STOP_EDITED
  | UPDATE_STOPS_FCM_STOPS_SWITCHED
  | UPDATE_STOPS_FCM_STOP_REMOVED
  | UPDATE_STOPS_FCM_BOTH_STOPS_REMOVED
  | UPDATE_STOPS_FCM_FIRST_STOP_REMOVED
  | UPDATE_STOPS_FCM_SECOND_STOP_REMOVED
  deriving (Show, Eq)

-- | Which overlay (title and image) a stop change gets, from the stops still to reach before and after it. Any
-- other change (3 or more stops, several changes at once) gets the general one.
stopChangeOverlayKey :: (a -> a -> Bool) -> [a] -> [a] -> StopChangeOverlayKey
stopChangeOverlayKey sameSpot old new = case (old, new) of
  ([], [_]) -> UPDATE_STOPS_FCM_STOP_ADDED
  ([], [_, _]) -> UPDATE_STOPS_FCM_TWO_STOPS_ADDED
  ([a], [x, y]) | sameSpot a x || sameSpot a y -> UPDATE_STOPS_FCM_TWO_STOPS_ADDED
  ([a], [x]) | not (sameSpot a x) -> UPDATE_STOPS_FCM_STOP_EDITED
  ([a, b], [x, y])
    | sameSpot a x /= sameSpot b y -> UPDATE_STOPS_FCM_STOP_EDITED
    | sameSpot a y && sameSpot b x -> UPDATE_STOPS_FCM_STOPS_SWITCHED
  ([_], []) -> UPDATE_STOPS_FCM_STOP_REMOVED
  ([_, _], []) -> UPDATE_STOPS_FCM_BOTH_STOPS_REMOVED
  ([a, b], [x])
    | sameSpot b x -> UPDATE_STOPS_FCM_FIRST_STOP_REMOVED
    | sameSpot a x -> UPDATE_STOPS_FCM_SECOND_STOP_REMOVED
  _ -> UPDATE_STOPS_FCM
