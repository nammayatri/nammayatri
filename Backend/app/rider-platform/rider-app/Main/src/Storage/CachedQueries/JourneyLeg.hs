{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.CachedQueries.JourneyLeg
  ( findJourneyIdByLegSearchId,
    findJourneyIdByRideSearchId,
    clearCache,
  )
where

import Domain.Types.Journey as Journey
import qualified Domain.Types.JourneyLeg as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Queries.JourneyLeg as Queries

findJourneyIdByLegSearchId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  m (Maybe (Id Journey.Journey))
findJourneyIdByLegSearchId legSearchId = IM.withInMemCache ["JourneyIdByLegSearchId", legSearchId] 3600 $ do
  Hedis.safeGet cacheKey >>= \case
    Just a -> pure a
    Nothing -> do
      journeyLeg <- Queries.findByLegSearchId (Just legSearchId)
      whenJust journeyLeg $ \leg -> do
        expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
        Hedis.setExp cacheKey leg.journeyId expTime
      return (journeyLeg <&> (.journeyId))
  where
    cacheKey = "CachedQueries:JourneyLeg:journeyIdByLegSearchId:" <> legSearchId

-- | Journey of a ride booking, looked up by the booking's ride search. Most ride searches have no journey leg, and the
-- booking status APIs repeat this lookup on every poll, so only the "no leg" answer is cached.
-- Safe because a leg is linked to a ride search right after that search is created, before it can have a booking.
-- Do not use it for FRFS searches: their leg can be created after the booking.
findJourneyIdByRideSearchId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  m (Maybe (Id Journey.Journey))
findJourneyIdByRideSearchId rideSearchId =
  Hedis.safeGet noLegKey >>= \case
    Just True -> pure Nothing
    _ -> do
      mbJourneyLeg <- Queries.findByLegSearchId (Just rideSearchId)
      when (isNothing mbJourneyLeg) $
        void . withTryCatch "cacheNoJourneyLegForRideSearch" $ Hedis.setExp noLegKey True noLegTTL
      pure $ mbJourneyLeg <&> (.journeyId)
  where
    noLegKey = "CachedQueries:JourneyLeg:noLegForRideSearch:" <> rideSearchId
    noLegTTL = 60 * 60

clearCache :: (CacheFlow m r) => Text -> m ()
clearCache legSearchId = do
  Hedis.del $ "CachedQueries:JourneyLeg:journeyIdByLegSearchId:" <> legSearchId
