module SharedLogic.SharedCab.Config
  ( SharedCabTunables (..),
    defaultTunables,
    tunablesFrom,
    tunablesOf,
    getTunables,
  )
where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

data SharedCabTunables = SharedCabTunables
  { ltsMaxAgeSec :: Int,
    nearbyDemandRadiusM :: Int,
    maxNearbyDemandStands :: Int,
    demandNudgeEnabled :: Bool,
    nudgeIntervalSec :: Int,
    nudgeWindowSec :: Int,
    nudgeMinRequestsPerRider :: Int,
    nudgeMinRiders :: Int,
    nudgeSessionSeenSec :: Int,
    nudgeMaxLookupsPerCity :: Int,
    nudgeIdleRadiusM :: Int,
    nudgeMergeRadiusM :: Int,
    nudgeMaxOptionsPerDriver :: Int,
    nudgeMaxIdleDriversPerRoute :: Int
  }
  deriving (Show, Eq, Generic)

defaultTunables :: SharedCabTunables
defaultTunables =
  SharedCabTunables
    { ltsMaxAgeSec = 60,
      nearbyDemandRadiusM = 2000,
      maxNearbyDemandStands = 50,
      demandNudgeEnabled = False,
      nudgeIntervalSec = 5 * 60,
      nudgeWindowSec = 10 * 60,
      nudgeMinRequestsPerRider = 3,
      nudgeMinRiders = 2,
      nudgeSessionSeenSec = 30,
      nudgeMaxLookupsPerCity = 20,
      nudgeIdleRadiusM = 1500,
      nudgeMergeRadiusM = 300,
      nudgeMaxOptionsPerDriver = 3,
      nudgeMaxIdleDriversPerRoute = 10
    }

tunablesFrom :: Maybe DRC.RiderConfig -> SharedCabTunables
tunablesFrom mbRc = tunablesOf (mbRc >>= (.sharedCabConfig))

tunablesOf :: Maybe DRC.SharedCabConfig -> SharedCabTunables
tunablesOf mbConfig =
  SharedCabTunables
    { ltsMaxAgeSec = pick (.ltsMaxAgeSec) (.ltsMaxAgeSec),
      nearbyDemandRadiusM = pickPositive (.nearbyDemandRadiusM) (.nearbyDemandRadiusM),
      maxNearbyDemandStands = pickPositive (.maxNearbyDemandStands) (.maxNearbyDemandStands),
      demandNudgeEnabled = pick (.demandNudgeEnabled) (.demandNudgeEnabled),
      nudgeIntervalSec = pickPositive (.nudgeIntervalSec) (.nudgeIntervalSec),
      nudgeWindowSec = pickPositive (.nudgeWindowSec) (.nudgeWindowSec),
      nudgeMinRequestsPerRider = pickPositive (.nudgeMinRequestsPerRider) (.nudgeMinRequestsPerRider),
      nudgeMinRiders = pickPositive (.nudgeMinRiders) (.nudgeMinRiders),
      nudgeSessionSeenSec = pickPositive (.nudgeSessionSeenSec) (.nudgeSessionSeenSec),
      nudgeMaxLookupsPerCity = pickPositive (.nudgeMaxLookupsPerCity) (.nudgeMaxLookupsPerCity),
      nudgeIdleRadiusM = pickPositive (.nudgeIdleRadiusM) (.nudgeIdleRadiusM),
      nudgeMergeRadiusM = pickPositive (.nudgeMergeRadiusM) (.nudgeMergeRadiusM),
      nudgeMaxOptionsPerDriver = pickPositive (.nudgeMaxOptionsPerDriver) (.nudgeMaxOptionsPerDriver),
      nudgeMaxIdleDriversPerRoute = pickPositive (.nudgeMaxIdleDriversPerRoute) (.nudgeMaxIdleDriversPerRoute)
    }
  where
    pick :: (DRC.SharedCabConfig -> Maybe a) -> (SharedCabTunables -> a) -> a
    pick get field = fromMaybe (field defaultTunables) (mbConfig >>= get)
    pickPositive :: (DRC.SharedCabConfig -> Maybe Int) -> (SharedCabTunables -> Int) -> Int
    pickPositive get = pick (mfilter (> 0) . get)

getTunables :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m SharedCabTunables
getTunables cityId = tunablesFrom <$> getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
