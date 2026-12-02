{-# OPTIONS_GHC -Wwarn=unused-imports #-}

module Domain.Action.Dashboard.Management.DriverOnlineTime
  ( postDriverOnlineTimeDriverOnlineTime,
    postDriverOnlineTimeDriverOnlineTimeSingle,
  )
where

import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime as Common
import qualified Dashboard.Common as DC
import qualified Data.Time as Time
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.DriverOnlineTime as SDOT
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Person as QPerson
import Tools.Error

-- | Bulk: real online time for a list of drivers on a (merchant-local) date (ops/payout CSV upload).
-- Drivers outside the caller's merchant/operating-city scope are silently skipped so no
-- out-of-scope driver's data is returned (and existence outside the scope is not revealed).
postDriverOnlineTimeDriverOnlineTime ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverOnlineTimeReq ->
  Environment.Flow Common.DriverOnlineTimeResp
postDriverOnlineTimeDriverOnlineTime merchantShortId opCity req = do
  when (null req.driverIds) $ throwError (InvalidRequest "driverIds cannot be empty")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  (day, fromDate, toDate, maxGapSeconds) <- SDOT.resolveDateWindow merchantOpCityId req.date req.maxGapSeconds
  results <- fmap catMaybes $
    forM req.driverIds $ \driverId -> do
      inScope <- isDriverInScope merchant merchantOpCityId driverId
      if inScope
        then do
          res <- SDOT.computeDriverOnlineTime (cast driverId) fromDate toDate maxGapSeconds
          pure $ Just (toItem day driverId res)
        else pure Nothing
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
  (day, fromDate, toDate, maxGapSeconds) <- SDOT.resolveDateWindow merchantOpCityId req.date req.maxGapSeconds
  res <- SDOT.computeDriverOnlineTime (cast req.driverId) fromDate toDate maxGapSeconds
  pure $ toItem day req.driverId res

-- | True iff the driver exists and belongs to the given merchant + operating city.
-- Returns False (never throws) for missing or out-of-scope drivers, so bulk callers can skip them.
isDriverInScope :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DC.Driver -> Environment.Flow Bool
isDriverInScope merchant merchantOpCityId driverId = do
  mbDriver <- QPerson.findById (cast driverId)
  pure $ case mbDriver of
    Just driver -> merchant.id == driver.merchantId && driver.merchantOperatingCityId == merchantOpCityId
    Nothing -> False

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
