module Domain.Action.UI.OnlineTime (postDriverOnlineTimeRefresh) where

import qualified API.Types.UI.OnlineTime as Common
import qualified Data.Time as Time
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.DriverOnlineTime as SDOT
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

-- | ClickHouse online-time totals for Saarthi. Does not write campaign onlineMinutes:
-- those come from LTS via POST /driver/onlineHours. Mixing the two interval shapes
-- in one period set would count the same minutes twice. The ping watermark still
-- advances inside the refresh after today's totals are cached.
postDriverOnlineTimeRefresh ::
  (Maybe (Id DP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Common.RefreshDriverOnlineTimeReq ->
  Environment.Flow Common.RefreshDriverOnlineTimeResp
postDriverOnlineTimeRefresh (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  checkSlidingWindowLimitWithOptions (refreshHitsKey personId) refreshRateLimitOptions
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  (day, res, _mbCampaignSlice, _isToday) <-
    SDOT.refreshDriverOnlineTimeWithIntervals
      personId
      req.date
      req.maxGapSeconds
      transporterConfig.timeDiffFromUtc
      now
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
      lastPingAt = r.lastPingAt,
      lastUpdatedAt = r.lastUpdatedAt
    }

-- | At most 5 refreshes per driver per minute (request path reads ClickHouse once).
refreshRateLimitOptions :: APIRateLimitOptions
refreshRateLimitOptions = APIRateLimitOptions {limit = 5, limitResetTimeInSec = 60}

refreshHitsKey :: Id DP.Person -> Text
refreshHitsKey personId = "DriverOnlineTimeRefreshHits:" <> personId.getId <> ":hitsCount"
