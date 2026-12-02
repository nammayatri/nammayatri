{-# OPTIONS_GHC -Wwarn=unused-imports #-}

module Domain.Action.Dashboard.Management.DriverOnlineTime
  ( postDriverOnlineTimeDriverOnlineTime,
    postDriverOnlineTimeDriverOnlineTimeSingle,
  )
where

import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime as Common
import qualified Dashboard.Common as DC
import qualified Domain.Types.Merchant as DM
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverOnlineTime as SDOT
import Tools.Error

-- | Bulk: real online time for a list of drivers over a window (ops/payout CSV upload).
postDriverOnlineTimeDriverOnlineTime ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverOnlineTimeReq ->
  Environment.Flow Common.DriverOnlineTimeResp
postDriverOnlineTimeDriverOnlineTime _merchantShortId _opCity req = do
  when (null req.driverIds) $ throwError (InvalidRequest "driverIds cannot be empty")
  (fromDate, toDate, maxGapSeconds) <- SDOT.resolveWindow req.fromDate req.toDate req.maxGapSeconds
  results <- forM req.driverIds $ \driverId -> do
    res <- SDOT.computeDriverOnlineTime (cast driverId) fromDate toDate maxGapSeconds
    pure $ toItem driverId res
  pure $ Common.DriverOnlineTimeResp {results}

-- | Single-driver convenience lookup (no CSV needed).
postDriverOnlineTimeDriverOnlineTimeSingle ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverOnlineTimeSingleReq ->
  Environment.Flow Common.DriverOnlineTimeItem
postDriverOnlineTimeDriverOnlineTimeSingle _merchantShortId _opCity req = do
  (fromDate, toDate, maxGapSeconds) <- SDOT.resolveWindow req.fromDate req.toDate req.maxGapSeconds
  res <- SDOT.computeDriverOnlineTime (cast req.driverId) fromDate toDate maxGapSeconds
  pure $ toItem req.driverId res

toItem :: Id DC.Driver -> SDOT.OnlineTimeResult -> Common.DriverOnlineTimeItem
toItem driverId r =
  Common.DriverOnlineTimeItem
    { driverId = driverId,
      onlineSeconds = r.onlineSeconds,
      onlineHours = r.onlineHours,
      onRideSeconds = r.onRideSeconds,
      excludedGapSeconds = r.excludedGapSeconds,
      pingCount = r.pingCount,
      firstPingAt = r.firstPingAt,
      lastPingAt = r.lastPingAt
    }
