-- | Local-time helpers of the corporate shuttle: the city's offset from UTC, and the pure rules on top of it
-- (unit-tested in test/SharedCabPassRulesTests.hs).
module SharedLogic.SharedCabPass
  ( cityTimeDiff,
    localDay,
    localMidnightUtc,
    departureAt,
  )
where

import qualified Data.Time as DT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import Environment (Flow)
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

cityTimeDiff :: Id DMOC.MerchantOperatingCity -> Flow Seconds
cityTimeDiff cityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe (Seconds 19800) (\(config :: DRC.RiderConfig) -> config.timeDiffFromUtc) mbRiderConfig

localDay :: Seconds -> UTCTime -> DT.Day
localDay timeDiff t = DT.utctDay $ addUTCTime (fromIntegral timeDiff.getSeconds) t

localMidnightUtc :: Seconds -> DT.Day -> UTCTime
localMidnightUtc timeDiff day = addUTCTime (negate $ fromIntegral timeDiff.getSeconds) (DT.UTCTime day 0)

-- | GTFS departure: seconds after local midnight of the service day (may exceed 24h for a late trip).
departureAt :: Seconds -> DT.Day -> Int -> UTCTime
departureAt timeDiff day secondsAfterMidnight = addUTCTime (fromIntegral secondsAfterMidnight) (localMidnightUtc timeDiff day)
