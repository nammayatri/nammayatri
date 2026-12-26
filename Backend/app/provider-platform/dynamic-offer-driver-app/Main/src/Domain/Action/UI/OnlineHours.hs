module Domain.Action.UI.OnlineHours
  ( postDriverOnlineHours,
  )
where

import qualified API.Types.UI.OnlineHours as API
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
import qualified Lib.IncentiveJourney as IJ
import qualified SharedLogic.DriverOnlineHours as SDOH
import qualified SharedLogic.IncentiveJourney as SIJ
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..), getCampaignControls)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

-- | Today's online time from LTS, written into campaign (incentive journey) stats. With a cjmId
-- only that campaign is synced and its timeBounds minutes are returned; otherwise every campaign
-- the driver is tracked in is synced. This is the live writer of campaign onlineMinutes.
-- ClickHouse /driver/onlineTime/refresh does not write campaign bags.
postDriverOnlineHours ::
  (Maybe (Id DP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  API.DriverOnlineHoursReq ->
  Environment.Flow API.DriverOnlineHoursResp
postDriverOnlineHours (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  checkSlidingWindowLimitWithOptions (onlineHoursHitsKey personId) onlineHoursRateLimitOptions
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mbControls <- forM req.cjmId $ \cjmId ->
    getCampaignControls cjmId >>= fromMaybeM (InvalidRequest $ "Campaign not found: " <> cjmId.getId)
  now <- getCurrentTime
  let today = Time.utctDay (addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) now)
  dayOnline <- SDOH.getLtsDayOnlineTime merchantId personId today
  when (SDOH.ltsHoursMissing dayOnline) $
    throwError $
      InternalError $
        "LTS online hours missing hour buckets for driver " <> personId.getId
  let intervals = SDOH.hourBucketIntervals today dayOnline.hourlySeconds
  void $ SIJ.syncTodayLtsOnlineMinutesToCampaign personId merchantId merchantOpCityId transporterConfig req.cjmId intervals
  pure
    API.DriverOnlineHoursResp
      { date = today,
        onlineSeconds = dayOnline.onlineSeconds,
        onlineHours = fromIntegral dayOnline.onlineSeconds / 3600,
        timeBoundedOnlineMinutes = (\controls -> fst (IJ.onlineMinutesInsideOutsideIntervals controls.timeBounds intervals)) <$> mbControls,
        lastUpdatedAt = dayOnline.lastUpdatedAt
      }

-- | At most 5 calls per driver per minute: each one runs the campaign stats sync.
onlineHoursRateLimitOptions :: APIRateLimitOptions
onlineHoursRateLimitOptions = APIRateLimitOptions {limit = 5, limitResetTimeInSec = 60}

onlineHoursHitsKey :: Id DP.Person -> Text
onlineHoursHitsKey personId = "DriverOnlineHoursHits:" <> personId.getId <> ":hitsCount"
