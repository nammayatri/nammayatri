{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

module Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle where

import qualified Domain.Types.VehicleCategory as DTV
import Kernel.Prelude
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common (HighPrecMoney, Seconds)
import Kernel.Types.Id
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.Common as Common
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS

-- | App-injected callbacks for dashboard (+ UI) incentive-journey handlers.
data ServiceHandle m = ServiceHandle
  { findMerchantByShortId :: ShortId Common.Merchant -> m Common.MerchantInfo,
    getMerchantOpCityId :: Common.MerchantInfo -> Context.City -> m (Id Common.MerchantOperatingCity),
    -- | Paginated / filtered journey templates (DB limit+offset).
    getJourneys ::
      Maybe Int ->
      Maybe Int ->
      Maybe (Id DIJ.IncentiveJourney) ->
      Maybe DIJ.IncentiveJourneyType ->
      m [DIJ.IncentiveJourney],
    -- | Load only specific journey ids (eval / UI assignment paths).
    getJourneysByIds :: [Id DIJ.IncentiveJourney] -> m [DIJ.IncentiveJourney],
    getOneJourney :: Id DIJ.IncentiveJourney -> m (Maybe DIJ.IncentiveJourney),
    getMilestonesByJourneyId :: Id DIJ.IncentiveJourney -> m [DIJM.IncentiveJourneyMilestone],
    clearJourneyCache :: DIJ.IncentiveJourney -> m (),
    clearMilestoneCacheByJourneyId :: Id DIJ.IncentiveJourney -> m (),
    clearAssignmentCacheByPersonId :: Id Common.Person -> m (),
    clearAssignmentCacheByCohortMappingId :: Id DCJM.CohortJourneyMapping -> m (),
    clearAutoApplyCacheByMerchantAndCity :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> [Maybe DTV.VehicleCategory] -> m (),
    -- | Local UTC offset for day-bound history / UI local time (TransporterConfig / RiderConfig).
    getTimeDiffFromUtc :: Id Common.MerchantOperatingCity -> m Seconds,
    findPersonById :: Id Common.Person -> m (Maybe Common.PersonInfo),
    -- | Eval / UI / slot checks: OptIn only when period-active (optedInAt + optInPeriod).
    findAssignmentsByUserId :: Id Common.Person -> m [IJ.JourneyAssignment],
    -- | Dashboard / driver list memberships: includes pending OptIn invites.
    findDashboardAssignmentsByUserId :: Id Common.Person -> m [IJ.JourneyAssignment],
    findStatsHistoryByPersonId ::
      Id Common.Person ->
      UTCTime ->
      UTCTime ->
      Maybe Int ->
      Maybe Int ->
      m [DIJS.IncentiveJourneyStats],
    findStatsByPersonIdAndPeriodKey :: Id Common.Person -> Text -> m [DIJS.IncentiveJourneyStats],
    findStatsByPersonIdCjmAndPeriodKey ::
      Id Common.Person ->
      Id DCJM.CohortJourneyMapping ->
      Text ->
      m [DIJS.IncentiveJourneyStats],
    -- | Provider dashboard waive. App loads TransporterConfig / vehicle as needed.
    waiveDriverMilestone ::
      Maybe
        ( Id Common.Person ->
          Id Common.Merchant ->
          Id Common.MerchantOperatingCity ->
          DIJ.IncentiveJourney ->
          Id DCJM.CohortJourneyMapping ->
          Id DIJM.IncentiveJourneyMilestone ->
          Text ->
          m ()
        ),
    -- | Provider dashboard: diagnose / catch-up streak-end or periodDays-slice reward.
    inspectOrTriggerStreakEnd ::
      Maybe
        ( Id Common.Person ->
          Id Common.Merchant ->
          Id Common.MerchantOperatingCity ->
          DIJ.IncentiveJourney ->
          DCJM.CohortJourneyMapping ->
          Text -> -- periodKey
          Bool -> -- trigger
          m IJ.StreakEndInspectResult
        ),
    waiveRiderMilestone ::
      Maybe
        ( Id Common.Person ->
          Id Common.Merchant ->
          Id Common.MerchantOperatingCity ->
          DIJ.IncentiveJourney ->
          Id DCJM.CohortJourneyMapping ->
          Id DIJM.IncentiveJourneyMilestone ->
          Text ->
          m ()
        ),
    -- | Provider only: copy the uploaded CSV temp file to the object key before the job is scheduled.
    putBulkAssignCsv :: Maybe (Text -> FilePath -> m ()),
    -- | Provider only: schedule BulkUserCohortMappingUpload job after domain run row is written.
    -- operationType: "Assign" | "Unassign" (job CSV schema + UCM action).
    scheduleBulkUpload ::
      Maybe
        ( Id Common.Merchant ->
          Id Common.MerchantOperatingCity ->
          Text -> -- s3FilePath
          UTCTime -> -- scheduledAt
          Int -> -- batchSize
          Int -> -- rescheduleDelaySeconds
          Text -> -- runId
          Text -> -- operationType
          m ()
        ),
    -- | Special location id -> display name for UI (provider).
    findSpecialLocationNameById :: Maybe (Text -> m (Maybe Text)),
    loadJourneyMilestones :: Id DIJ.IncentiveJourney -> m [DIJM.IncentiveJourneyMilestone],
    -- | Driver-app: sync IJCampaign person tag (+ AA reconcile). Rider leaves Nothing.
    -- Nothing payload clears all IJCampaign tags.
    syncCampaignMembership :: Maybe (Id Common.Person -> Maybe CampaignSync.CampaignHotPathSync -> m ()),
    -- | Driver-app: remove one CJM from IJCampaign tag (+ AA reconcile). Rider leaves Nothing.
    clearCampaignMembership :: Maybe (Id Common.Person -> Id DCJM.CohortJourneyMapping -> m ()),
    findCampaignCancellationAmounts :: Maybe (Id Common.MerchantOperatingCity -> m [(Id DCJM.CohortJourneyMapping, HighPrecMoney)])
  }

defaultBatchSize :: Int
defaultBatchSize = 500

defaultRescheduleDelaySeconds :: Int
defaultRescheduleDelaySeconds = 2

maxBatchSize :: Int
maxBatchSize = 2000

clampBatchSize :: Int -> Int
clampBatchSize n
  | n <= 0 = defaultBatchSize
  | n > maxBatchSize = maxBatchSize
  | otherwise = n
