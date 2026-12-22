module Domain.Action.UI.DriverRideRequestStats (getDriverStatsRideRequests) where

import qualified API.Types.UI.DriverRideRequestStats as APIT
import qualified Data.Time as Time
import qualified Domain.Types.Common as DI
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Storage.Clickhouse.SearchRequestForDriver as CHSRFD
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

-- | Ride requests the driver accepted, rejected or ignored on one merchant-local date (today
-- when omitted), at most 7 days back. Ignored = no response before the request timed out, or
-- pulled (another driver took it or the customer cancelled while it was on the driver's screen).
getDriverStatsRideRequests ::
  ( Maybe (Id Domain.Types.Person.Person),
    Id Domain.Types.Merchant.Merchant,
    Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Maybe Time.Day ->
  Environment.Flow APIT.DriverRideRequestStatsResp
getDriverStatsRideRequests (mbPersonId, _merchantId, merchantOpCityId) mbDate = do
  driverId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  let tz = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
      localToday = Time.utctDay (addUTCTime tz now)
      date = fromMaybe localToday mbDate
  when (date > localToday) $
    throwError $ InvalidRequest "date must not be in the future"
  when (date < Time.addDays (negate maxDaysBack) localToday) $
    throwError $ InvalidRequest ("date must not be more than " <> show maxDaysBack <> " days old")
  let cacheKey = makeCacheKey driverId date
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let dayStart = addUTCTime (negate tz) (Time.UTCTime date 0)
          -- The ClickHouse query's upper bound is inclusive and second-precise: stop 1s before midnight.
          dayLastSecond = addUTCTime (-1) $ addUTCTime (negate tz) (Time.UTCTime (Time.addDays 1 date) 0)
          settledUntil = addUTCTime (negate settleWindow) now
          windowEnd = min dayLastSecond settledUntil
      counts <-
        if windowEnd < dayStart
          then pure []
          else
            CHSRFD.findSearchRequestStatsByDayEither driverId dayStart windowEnd
              >>= either
                ( \err -> do
                    logError $ "Ride request stats ClickHouse read failed for driver " <> driverId.getId <> ": " <> err
                    throwError $ InternalError "Failed to fetch ride request stats"
                )
                pure
      let resp = buildResp date counts
          -- A day that ended over an hour ago has all its responses in ClickHouse, even with Kafka lag.
          ttl = if dayLastSecond <= addUTCTime (negate finalizedAfter) now then settledDayCacheTtlSeconds else cacheTtlSeconds
      Redis.setExp cacheKey resp ttl
      pure resp

-- | Rows are (UTC day, latest response per request, distinct requests, those of them pulled while
-- still hidden); the window is one local day, so the UTC day is summed over.
buildResp :: Time.Day -> [(Time.Day, Maybe DI.SearchRequestForDriverResponse, Int, Int)] -> APIT.DriverRideRequestStatsResp
buildResp date counts =
  let countOf r = sum [n | (_, r', n, _) <- counts, r' == r]
      acceptedCount = countOf (Just DI.Accept)
      rejectedCount = countOf (Just DI.Reject)
      ignoredCount = countOf Nothing + countOf (Just DI.Pulled)
      notShownCount = sum [n | (_, Just DI.Pulled, _, n) <- counts]
      totalRequests = acceptedCount + rejectedCount + ignoredCount
      acceptanceRate =
        if totalRequests == 0
          then Nothing
          else Just $ fromIntegral (round (fromIntegral acceptedCount * 1000 / fromIntegral totalRequests :: Double) :: Int) / 10
   in APIT.DriverRideRequestStatsResp {..}

maxDaysBack :: Integer
maxDaysBack = 7

-- | Requests created in the last 10 minutes are left out: one may still be answered, or its
-- response may not have reached ClickHouse yet, and would otherwise count as ignored.
settleWindow :: NominalDiffTime
settleWindow = 10 * 60

-- | ClickHouse is read at most once per driver and date in this window, for a day still in progress.
cacheTtlSeconds :: Int
cacheTtlSeconds = 5 * 60

-- | How long after a day ends its counts are treated as final.
finalizedAfter :: NominalDiffTime
finalizedAfter = 60 * 60

-- | For a day that ended more than finalizedAfter ago.
settledDayCacheTtlSeconds :: Int
settledDayCacheTtlSeconds = 24 * 60 * 60

makeCacheKey :: Id Domain.Types.Person.Person -> Time.Day -> Text
makeCacheKey driverId date = "DriverRideRequestStats:" <> driverId.getId <> ":" <> show date
