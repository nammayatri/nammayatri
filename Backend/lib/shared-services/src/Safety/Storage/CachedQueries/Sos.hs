{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Safety.Storage.CachedQueries.Sos
  ( findByRideId,
    clearCache,
    clearAllCacheKeys,
    cacheSosIdByRideId,
    updateStatusToNotResolvedIfPendingByRideId,
    withSosWriteLock,
  )
where

import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Common as Common
import qualified Safety.Domain.Types.Sos as DSos
import qualified Safety.Storage.Beam.Sos as Beam
import qualified Safety.Storage.BeamFlow as BeamFlow
import qualified Safety.Storage.Queries.Sos as QSos
import qualified Sequelize as Se

findByRideId :: (BeamFlow.BeamFlow m r) => Id Common.Ride -> m (Maybe DSos.Sos)
findByRideId rideId = do
  Hedis.safeGet (makeIdKey rideId) >>= \case
    Just sos -> pure (Just sos)
    Nothing -> do
      mbSos <- QSos.findByRideId (Just rideId)
      whenJust mbSos $ \sos -> cacheSosIdByRideId rideId sos
      pure mbSos

cacheSosIdByRideId :: (CacheFlow m r) => Id Common.Ride -> DSos.Sos -> m ()
cacheSosIdByRideId rideId sos = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  let idKey = makeIdKey rideId
  Hedis.setExp idKey sos expTime

makeIdKey :: Id Common.Ride -> Text
makeIdKey rideId = "CachedQueries:Sos:RideId-" <> rideId.getId

clearCache :: (CacheFlow m r) => Id Common.Ride -> m ()
clearCache rideId = Hedis.runInMultiCloudRedisWrite $ Hedis.del $ makeIdKey rideId

clearAllCacheKeys :: (CacheFlow m r) => DSos.Sos -> m ()
clearAllCacheKeys sos = whenJust sos.rideId clearCache

updateStatusToNotResolvedIfPendingByRideId :: (BeamFlow.BeamFlow m r) => Id Common.Ride -> m ()
updateStatusToNotResolvedIfPendingByRideId rideId = do
  mbSos <-
    findOneWithKV
      [ Se.And
          [ Se.Is Beam.rideId $ Se.Eq (Just rideId.getId),
            Se.Is Beam.status $ Se.Eq DSos.Pending
          ]
      ]
  whenJust mbSos $ \sos -> do
    _now <- getCurrentTime
    withSosWriteLock sos.id $
      updateWithKV
        [Se.Set Beam.status DSos.NotResolved, Se.Set Beam.updatedAt _now]
        [ Se.And
            [ Se.Is Beam.rideId $ Se.Eq (Just rideId.getId),
              Se.Is Beam.status $ Se.Eq DSos.Pending
            ]
        ]
    clearAllCacheKeys sos

-- | Runs one update of an SOS row at a time. A KV update reads the whole row,
-- changes its columns and writes it back, so two at once (the primary and the
-- secondary ticket id are saved in parallel) would undo each other. After about
-- 3 seconds the update runs anyway: an SOS is never held up by the lock.
withSosWriteLock :: (CacheFlow m r, MonadFlow m) => Id DSos.Sos -> m a -> m a
withSosWriteLock sosId update = do
  locked <- waitForLock maxAttempts
  if locked
    then do
      result <- withTryCatch "sosWriteLock" update
      Hedis.unlockRedis lockKey
      either throwM pure result
    else do
      logWarning $ "SOS write lock not free, updating anyway sosId=" <> sosId.getId
      update
  where
    lockKey = "Sos:WriteLock:SosId-" <> sosId.getId
    lockExpiry = 5
    maxAttempts = 60 :: Int
    waitForLock attemptsLeft = do
      locked <- Hedis.tryLockRedis lockKey lockExpiry
      if locked || attemptsLeft <= 1
        then pure locked
        else threadDelay 50000 >> waitForLock (attemptsLeft - 1)
