module Storage.CachedQueries.SystemConfigs.RideEndFastPath
  ( findRideEndLevel,
  )
where

import qualified Data.HashMap.Strict as HM
import Domain.Types.Extra.RideEndFastPath
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified EulerHS.Language as L
import EulerHS.Types (OptionEntity)
import Kernel.Prelude
import qualified Kernel.Storage.Queries.SystemConfigs as KSQS
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.SystemConfigs ()

data RideEndFastPathOption = RideEndFastPathOption
  deriving stock (Generic, Typeable, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

data CachedRideEndFastPath = CachedRideEndFastPath
  { config :: RideEndFastPathConfig,
    readAt :: UTCTime
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

instance OptionEntity RideEndFastPathOption CachedRideEndFastPath

rideEndFastPathConfigId :: Text
rideEndFastPathConfigId = "ride_end_fast_path"

rideEndFastPathCacheTtl :: NominalDiffTime
rideEndFastPathCacheTtl = 60

findRideEndLevel :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m RideEndLevel
findRideEndLevel merchantOpCityId = do
  fastPath <- findRideEndFastPathConfig
  pure $ fromMaybe fastPath.defaultLevel (HM.lookup merchantOpCityId.getId fastPath.cityLevels)

-- | A missing row, bad JSON or a failed read turns the fast path off, never keeps the last value: deleting the row is
-- the way back.
findRideEndFastPathConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => m RideEndFastPathConfig
findRideEndFastPathConfig = do
  now <- getCurrentTime
  mbCached <- L.getOption RideEndFastPathOption
  case mbCached of
    Just cached | diffUTCTime now cached.readAt <= rideEndFastPathCacheTtl -> pure cached.config
    _ -> do
      mbConfigText <- either (const Nothing) identity <$> withTryCatch "findRideEndFastPathConfig" (KSQS.findById rideEndFastPathConfigId)
      let config = fromMaybe fastPathOff (decodeFromText' mbConfigText)
      L.setOption RideEndFastPathOption CachedRideEndFastPath {config, readAt = now}
      pure config
