{-# OPTIONS_GHC -Wwarn=unused-imports #-}

module Domain.Action.UI.OnlineTime (postDriverOnlineTimeRefresh) where

import qualified API.Types.UI.OnlineTime as Common
import qualified Data.Time as Time
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified SharedLogic.DriverOnlineTime as SDOT
import Tools.Error

-- | Driver-app refresh: recompute THIS driver's real online time for a (merchant-local) date
-- (driver id from the auth token, never the body) from the ClickHouse ping stream, write a
-- shadow cache, and return the fresh value. Rate-limited because it reads the analytics store.
postDriverOnlineTimeRefresh ::
  (Maybe (Id DP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Common.RefreshDriverOnlineTimeReq ->
  Environment.Flow Common.RefreshDriverOnlineTimeResp
postDriverOnlineTimeRefresh (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  checkSlidingWindowLimitWithOptions (refreshHitsKey personId) refreshRateLimitOptions
  (day, fromDate, toDate, maxGapSeconds) <- SDOT.resolveDateWindow merchantOpCityId req.date req.maxGapSeconds
  res <- SDOT.computeDriverOnlineTime personId fromDate toDate maxGapSeconds
  SDOT.cacheRealOnlineResult personId day res
  pure $ toResp day res

toResp :: Time.Day -> SDOT.OnlineTimeResult -> Common.RefreshDriverOnlineTimeResp
toResp day r =
  Common.RefreshDriverOnlineTimeResp
    { date = day,
      onlineSeconds = r.onlineSeconds,
      onlineHours = r.onlineHours,
      onRideSeconds = r.onRideSeconds,
      excludedGapSeconds = r.excludedGapSeconds,
      pingCount = r.pingCount,
      firstPingAt = r.firstPingAt,
      lastPingAt = r.lastPingAt
    }

-- | At most 5 refreshes per driver per minute (this call hits ClickHouse).
refreshRateLimitOptions :: APIRateLimitOptions
refreshRateLimitOptions = APIRateLimitOptions {limit = 5, limitResetTimeInSec = 60}

refreshHitsKey :: Id DP.Person -> Text
refreshHitsKey personId = "DriverOnlineTimeRefreshHits:" <> personId.getId <> ":hitsCount"
