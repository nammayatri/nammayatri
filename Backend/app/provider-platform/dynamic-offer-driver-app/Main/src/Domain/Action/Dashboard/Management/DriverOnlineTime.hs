module Domain.Action.Dashboard.Management.DriverOnlineTime
  ( postDriverOnlineTimeDriverOnlineTime,
    postDriverOnlineTimeDriverOnlineTimeSingle,
  )
where

import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime as Common
import qualified Dashboard.Common as DC
import qualified Data.Map.Strict as Map
import qualified Data.Time as Time
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.DriverOnlineTime as SDOT
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import Tools.Error

-- | Max driver ids accepted in one bulk request.
maxBulkDriverIds :: Int
maxBulkDriverIds = 500

-- | Bulk: real online time for a list of drivers on a (merchant-local) date (ops/payout CSV upload).
-- Scope is enforced with a single batched Person lookup; out-of-scope / unknown drivers are silently
-- dropped. Pings for all in-scope drivers are fetched in ONE ClickHouse query.
postDriverOnlineTimeDriverOnlineTime ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverOnlineTimeReq ->
  Environment.Flow Common.DriverOnlineTimeResp
postDriverOnlineTimeDriverOnlineTime merchantShortId opCity req = do
  when (null req.driverIds) $ throwError (InvalidRequest "driverIds cannot be empty")
  when (length req.driverIds > maxBulkDriverIds) $
    throwError (InvalidRequest $ "driverIds limit exceeded, max allowed: " <> show maxBulkDriverIds)
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  (day, fromDate, toDate, maxGapSeconds, _isToday) <- resolveWindowForCity merchantOpCityId req.date req.maxGapSeconds
  -- batched scope check: one query, keep only drivers in this merchant + operating city
  let personIds = map (cast @DC.Driver @DP.Person) req.driverIds
  persons <- QPerson.findAllByPersonIds (map getId personIds)
  let inScopeIds = [p.id | p <- persons, merchant.id == p.merchantId, p.merchantOperatingCityId == merchantOpCityId]
  resultsMap <- SDOT.computeManyDriversOnlineTime inScopeIds fromDate toDate maxGapSeconds
  let results = [toItem day (cast pid) res | (pid, res) <- Map.toList resultsMap]
  pure $ Common.DriverOnlineTimeResp {results}

-- | Single-driver convenience lookup (no CSV needed).
postDriverOnlineTimeDriverOnlineTimeSingle ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverOnlineTimeSingleReq ->
  Environment.Flow Common.DriverOnlineTimeItem
postDriverOnlineTimeDriverOnlineTimeSingle merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  verifyDriverScope merchant merchantOpCityId (cast req.driverId)
  (day, fromDate, toDate, maxGapSeconds, _isToday) <- resolveWindowForCity merchantOpCityId req.date req.maxGapSeconds
  res <- SDOT.computeDriverOnlineTime (cast req.driverId) fromDate toDate maxGapSeconds
  pure $ toItem day req.driverId res

-- | One transporterConfig + now per request; resolveDateWindow is pure.
resolveWindowForCity ::
  Id DMOC.MerchantOperatingCity ->
  Maybe Time.Day ->
  Maybe Int ->
  Environment.Flow (Time.Day, UTCTime, UTCTime, Int, Bool)
resolveWindowForCity merchantOpCityId mbDate mbMaxGap = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  pure $ SDOT.resolveDateWindow transporterConfig.timeDiffFromUtc now mbDate mbMaxGap

-- | Reject with a uniform PersonDoesNotExist unless the driver is in the caller's scope,
-- so an out-of-scope driver is indistinguishable from a non-existent one.
verifyDriverScope :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> Environment.Flow ()
verifyDriverScope merchant merchantOpCityId personId = do
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && driver.merchantOperatingCityId == merchantOpCityId) $
    throwError (PersonDoesNotExist personId.getId)

toItem :: Time.Day -> Id DC.Driver -> SDOT.OnlineTimeResult -> Common.DriverOnlineTimeItem
toItem day driverId r =
  Common.DriverOnlineTimeItem
    { driverId = driverId,
      date = day,
      onlineSeconds = r.onlineSeconds,
      onlineHours = r.onlineHours,
      onRideSeconds = r.onRideSeconds,
      excludedGapSeconds = r.excludedGapSeconds,
      pingCount = r.pingCount,
      firstPingAt = r.firstPingAt,
      lastPingAt = r.lastPingAt
    }
