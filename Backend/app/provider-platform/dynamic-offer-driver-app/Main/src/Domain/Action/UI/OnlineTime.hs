{-# OPTIONS_GHC -Wwarn=unused-imports #-}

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
import qualified SharedLogic.IncentiveJourney as SIJ
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

-- | One CH fetch → response totals (sum of credited gaps). Today's campaign ij:bm/stats sync
-- is forked with the same intervals (no second CH). Rate-limited.
postDriverOnlineTimeRefresh ::
  (Maybe (Id DP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Common.RefreshDriverOnlineTimeReq ->
  Environment.Flow Common.RefreshDriverOnlineTimeResp
postDriverOnlineTimeRefresh (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  checkSlidingWindowLimitWithOptions (refreshHitsKey personId) refreshRateLimitOptions
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  (day, res, mbIntervals) <-
    SDOT.refreshDriverOnlineTimeWithIntervals
      personId
      merchantOpCityId
      req.date
      req.maxGapSeconds
      transporterConfig.timeDiffFromUtc
  now <- getCurrentTime
  let isToday =
        day
          == Time.utctDay (addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) now)
  when isToday $
    forM_ mbIntervals $ \intervals ->
      fork "IncentiveJourney:syncTodayPingOnlineMinutes" $
        SIJ.syncTodayPingOnlineMinutesToCampaign
          personId
          merchantId
          merchantOpCityId
          transporterConfig
          day
          intervals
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

-- | At most 5 refreshes per driver per minute (request path reads ClickHouse once).
refreshRateLimitOptions :: APIRateLimitOptions
refreshRateLimitOptions = APIRateLimitOptions {limit = 5, limitResetTimeInSec = 60}

refreshHitsKey :: Id DP.Person -> Text
refreshHitsKey personId = "DriverOnlineTimeRefreshHits:" <> personId.getId <> ":hitsCount"
