module Domain.Action.Dashboard.IncentiveJourney.IncentiveJourney
  ( getIncentiveJourneyList,
    postIncentiveJourneyCreate,
    getIncentiveJourneyMilestoneList,
    postIncentiveJourneyMilestoneCreate,
    putIncentiveJourneyMilestoneUpdate,
    getIncentiveJourneyStatsHistory,
    getIncentiveJourneyDriverAssignments,
    getIncentiveJourneyCohortJourneyMembers,
    postIncentiveJourneyStatsWaiveOff,
    postIncentiveJourneyStreakEndInspect,
    postIncentiveJourneyCohortCreate,
    getIncentiveJourneyCohortList,
    postIncentiveJourneyCohortJourneyCreate,
    postIncentiveJourneyCohortJourneyRoll,
    putIncentiveJourneyCohortJourneyUpdate,
    getIncentiveJourneyCohortJourneyList,
    postIncentiveJourneyAssign,
    postIncentiveJourneyOptIn,
    postIncentiveJourneyUnassign,
    postIncentiveJourneyAssignBulkFromS3,
    getIncentiveJourneyAssignBulkFromS3List,
    postIncentiveJourneyUnassignBulkFromS3,
    getIncentiveJourneyUnassignBulkFromS3List,
    postIncentiveJourneyAutoApplyCohortCreate,
    putIncentiveJourneyAutoApplyCohortUpdate,
    getIncentiveJourneyAutoApplyCohortList,
  )
where

import qualified API.Types.ProviderPlatform.IncentiveJourney.IncentiveJourney as Common
import qualified AWS.S3 as S3
import qualified Dashboard.Common
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Time (Day)
import qualified Domain.Action.UI.DriverAreaPreference as DAreaPref
import qualified Domain.Types.DriverPreferenceLock as DPL
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DTV
import qualified Domain.Types.VehicleVariant as VecVariant
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.Common as IJC
import qualified Lib.IncentiveJourney.Domain.Action.Dashboard.Provider as LibProvider
import Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle (ServiceHandle (..))
import qualified Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3 as DBulkAssign
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as Fields
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as Fields
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Storage.CachedQueries.Assignment as CQAssignment
import qualified Lib.IncentiveJourney.Storage.CachedQueries.AutoApplyCohortMapping as CQAuto
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourney as CQJourney
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourneyMilestone as CQMilestone
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourneyStats as CQStats
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyStatsExtra as QStats
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMapping as QUCM
import Lib.Scheduler.JobStorageType.SchedulerType (createJobByTime)
import SharedLogic.Allocator
  ( AllocatorJobType (..),
    BulkUserCohortMappingUploadJobData (..),
  )
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.FleetDriverSettings as FDS
import qualified SharedLogic.IncentiveJourney as SLJourney
import qualified SharedLogic.IncentiveJourney.CampaignControlsCache as CampaignControlsCache
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaignSync
import qualified SharedLogic.Merchant as SMerchant
import Storage.Beam.Finance ()
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverPreferenceLock as QDPL
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVeh
import qualified Tools.Fields as Fields

mkHandle :: ServiceHandle Environment.Flow
mkHandle =
  ServiceHandle
    { findMerchantByShortId = \shortId -> do
        merchant <- SMerchant.findMerchantByShortId (ShortId shortId.getShortId)
        pure
          IJC.MerchantInfo
            { id = cast merchant.id,
              shortId = ShortId merchant.shortId.getShortId
            },
      getMerchantOpCityId = \merchantInfo opCity -> do
        merchant <- SMerchant.findMerchantByShortId (ShortId merchantInfo.shortId.getShortId)
        CQMOC.getMerchantOpCityId Nothing merchant (Just opCity) <&> cast,
      getJourneys = \mbLimit mbOffset mbJourneyId mbJourneyType ->
        case mbJourneyId of
          Just journeyId -> do
            mbJourney <- CQJourney.findById IJ.DriverActor journeyId
            pure $
              case mbJourney of
                Just j | maybe True (== j.journeyType) mbJourneyType -> [j]
                _ -> []
          Nothing ->
            case mbJourneyType of
              Just jt -> CQJourney.findByJourneyType IJ.DriverActor mbLimit mbOffset jt
              Nothing -> CQJourney.findAll IJ.DriverActor mbLimit mbOffset,
      getJourneysByIds = CQJourney.findByIds IJ.DriverActor,
      getOneJourney = CQJourney.findById IJ.DriverActor,
      getMilestonesByJourneyId = CQMilestone.findByJourneyId IJ.DriverActor,
      clearJourneyCache = CQJourney.clearCache IJ.DriverActor,
      clearMilestoneCacheByJourneyId = CQMilestone.clearCacheByJourneyId IJ.DriverActor,
      clearAssignmentCacheByPersonId = CQAssignment.clearCacheByPersonId IJ.DriverActor,
      clearAssignmentCacheByCohortMappingId = CQAssignment.clearCacheByCohortMappingId IJ.DriverActor,
      clearAutoApplyCacheByMerchantAndCity = CQAuto.clearCacheByMerchantAndCity IJ.DriverActor,
      getTimeDiffFromUtc = \merchantOpCityId -> do
        transporterConfig <-
          getOneConfig
            (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
            Nothing
            >>= fromMaybeM (InvalidRequest "TransporterConfig not found")
        pure transporterConfig.timeDiffFromUtc,
      findPersonById = \personId -> do
        mbPerson <- QPerson.findById (cast personId)
        pure $
          mbPerson <&> \p ->
            IJC.PersonInfo
              { id = cast p.id,
                merchantId = cast p.merchantId,
                merchantOperatingCityId = cast p.merchantOperatingCityId
              },
      findAssignmentsByUserId = SLJourney.findAssignmentsByUserId . cast,
      findDashboardAssignmentsByUserId = SLJourney.findDashboardAssignmentsByUserId . cast,
      findStatsHistoryByPersonId = \personId dayStart dayEnd mbLimit mbOffset ->
        QStats.findHistoryByPersonIdAndCreatedAtRange personId dayStart dayEnd mbLimit mbOffset,
      findStatsByPersonIdAndPeriodKey = \personId periodKey ->
        QStats.findByPersonIdAndPeriodKey personId periodKey,
      findStatsByPersonIdCjmAndPeriodKey = CQStats.findByPersonIdAndCjmAndPeriodKey IJ.DriverActor,
      waiveDriverMilestone =
        Just $ \driverId merchantId merchantOpCityId journey cohortJourneyMappingId milestoneId periodKey -> do
          transporterConfig <-
            getOneConfig
              (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
              Nothing
              >>= fromMaybeM (InvalidRequest "TransporterConfig not found")
          mbVehicle <- QVeh.findById (cast driverId)
          let vehCategory = fmap (VecVariant.castVehicleVariantToVehicleCategory . (.variant)) mbVehicle
          SLJourney.waiveDriverMilestone
            (cast driverId)
            (cast merchantId)
            (cast merchantOpCityId)
            transporterConfig
            journey
            cohortJourneyMappingId
            milestoneId
            periodKey
            vehCategory
            Nothing,
      inspectOrTriggerStreakEnd =
        Just $ \driverId merchantId merchantOpCityId journey cjm periodKey trigger -> do
          transporterConfig <-
            getOneConfig
              (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
              Nothing
              >>= fromMaybeM (InvalidRequest "TransporterConfig not found")
          mbVehicle <- QVeh.findById (cast driverId)
          let vehCategory = fmap (VecVariant.castVehicleVariantToVehicleCategory . (.variant)) mbVehicle
          SLJourney.inspectOrTriggerStreakEndReward
            (cast driverId)
            (cast merchantId)
            (cast merchantOpCityId)
            transporterConfig
            journey
            cjm
            periodKey
            trigger
            vehCategory
            Nothing,
      waiveRiderMilestone = Nothing,
      putBulkAssignCsv = Just $ \s3Path filePath -> do
        bytes <- liftIO $ BS.readFile filePath
        when (BS.null bytes) $ throwError (InvalidRequest "csv file must not be empty")
        S3.putRaw (T.unpack s3Path) bytes "text/csv",
      scheduleBulkUpload =
        Just $ \merchantId merchantOpCityId s3Path scheduledAt batchSize delaySecs runIdText operationType -> do
          let jobData =
                BulkUserCohortMappingUploadJobData
                  { merchantId = cast merchantId,
                    merchantOperatingCityId = cast merchantOpCityId,
                    s3FilePath = s3Path,
                    offset = 0,
                    batchSize = batchSize,
                    rescheduleDelaySeconds = delaySecs,
                    runId = runIdText,
                    attemptCount = Just 1,
                    operationType = Just operationType
                  }
          createJobByTime @_ @'BulkUserCohortMappingUpload (Just (cast merchantId)) (Just (cast merchantOpCityId)) scheduledAt jobData,
      findSpecialLocationNameById = Nothing,
      loadJourneyMilestones = SLJourney.loadJourneyMilestones,
      syncCampaignMembership = Just $ \personId mbPayload -> do
        MgCampaignSync.syncCampaignMembership personId mbPayload
        FDS.reconcileAutoAssignAfterMgSync personId (fmap (.snapshot) mbPayload),
      clearCampaignMembership = Just SLJourney.clearDriverCampaignMembership,
      findCampaignCancellationAmounts = Nothing
    }

getIncentiveJourneyList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (Id Dashboard.Common.IncentiveJourney) ->
  Maybe Common.IncentiveJourneyType ->
  Environment.Flow Common.IncentiveJourneyListRes
getIncentiveJourneyList merchantShortId opCity =
  LibProvider.getIncentiveJourneyList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyReq ->
  Environment.Flow Common.CreateIncentiveJourneyRes
postIncentiveJourneyCreate merchantShortId opCity =
  LibProvider.postIncentiveJourneyCreate mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyMilestoneList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.IncentiveJourney ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.IncentiveJourneyMilestoneListRes
getIncentiveJourneyMilestoneList merchantShortId opCity =
  LibProvider.getIncentiveJourneyMilestoneList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyMilestoneCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyMilestoneReq ->
  Environment.Flow Common.CreateIncentiveJourneyMilestoneRes
postIncentiveJourneyMilestoneCreate merchantShortId opCity =
  LibProvider.postIncentiveJourneyMilestoneCreate mkHandle (ShortId merchantShortId.getShortId) opCity

putIncentiveJourneyMilestoneUpdate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateIncentiveJourneyMilestoneReq ->
  Environment.Flow APISuccess
putIncentiveJourneyMilestoneUpdate merchantShortId =
  LibProvider.putIncentiveJourneyMilestoneUpdate mkHandle (ShortId merchantShortId.getShortId)

getIncentiveJourneyStatsHistory ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.Driver ->
  Maybe (Id Dashboard.Common.IncentiveJourney) ->
  Maybe Int ->
  Maybe Int ->
  Day ->
  Day ->
  Environment.Flow Common.IncentiveJourneyStatsHistoryRes
getIncentiveJourneyStatsHistory merchantShortId opCity =
  LibProvider.getIncentiveJourneyStatsHistory mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyDriverAssignments ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.Driver ->
  Environment.Flow Common.IncentiveJourneyDriverAssignmentListRes
getIncentiveJourneyDriverAssignments merchantShortId opCity =
  LibProvider.getIncentiveJourneyDriverAssignments mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyCohortJourneyMembers ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.CohortJourneyMapping ->
  Maybe Common.OptInStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe (Id Dashboard.Common.Driver) ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.IncentiveJourneyCampaignMembersRes
getIncentiveJourneyCohortJourneyMembers merchantShortId opCity =
  LibProvider.getIncentiveJourneyCohortJourneyMembers mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyStatsWaiveOff ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.WaiveIncentiveJourneyMilestoneReq ->
  Environment.Flow APISuccess
postIncentiveJourneyStatsWaiveOff merchantShortId opCity =
  LibProvider.postIncentiveJourneyStatsWaiveOff mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyStreakEndInspect ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.InspectStreakEndRewardReq ->
  Environment.Flow Common.InspectStreakEndRewardRes
postIncentiveJourneyStreakEndInspect merchantShortId opCity =
  LibProvider.postIncentiveJourneyStreakEndInspect mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCohortCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortDetailsReq ->
  Environment.Flow Common.CreateCohortDetailsRes
postIncentiveJourneyCohortCreate merchantShortId opCity =
  LibProvider.postIncentiveJourneyCohortCreate mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyCohortList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow Common.CohortDetailsListRes
getIncentiveJourneyCohortList merchantShortId opCity =
  LibProvider.getIncentiveJourneyCohortList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCohortJourneyCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortJourneyMappingReq ->
  Environment.Flow Common.CreateCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyCreate merchantShortId opCity req = do
  validateCampaignAreaPreference merchantShortId opCity req.controlFeatures
  mbPolicy <- DPP.validateCampaignPolicy (Mg.parseControlFeatures req.controlFeatures)
  -- The create makes the campaign's id, so its lock row can only follow it. If the row's save fails, the error is
  -- reported and the campaign locks nothing (the row is the only record of what it locks) until it is saved again.
  res <- LibProvider.postIncentiveJourneyCohortJourneyCreate mkHandle (ShortId merchantShortId.getShortId) opCity req
  saveCampaignLock merchantShortId opCity res.cohortJourneyMappingId mbPolicy
  pure res

postIncentiveJourneyCohortJourneyRoll ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.RollCohortJourneyMappingReq ->
  Environment.Flow Common.RollCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyRoll merchantShortId opCity req = do
  -- The rolled campaign's lock (both rows) and priority, read from its rows: the cached controls can be a minute old.
  mbRow <- QDPL.findByLockerTypeAndLockerId DPL.Campaign req.cohortJourneyMappingId.getId
  mbAutoAssignRow <- QDPL.findByLockerTypeAndLockerId DPL.CampaignAutoAssign req.cohortJourneyMappingId.getId
  let autoAssignRules = maybe [] (.policy.rules) mbAutoAssignRow
      withAutoAssign row = DDPP.PreferencePolicy row.policy.hidden (row.policy.rules <> autoAssignRules)
      mbPolicy = (\row -> (withAutoAssign row, row.priority)) <$> mbRow
  res <- LibProvider.postIncentiveJourneyCohortJourneyRoll mkHandle (ShortId merchantShortId.getShortId) opCity req
  saveCampaignLock merchantShortId opCity res.cohortJourneyMappingId mbPolicy
  pure res

putIncentiveJourneyCohortJourneyUpdate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateCohortJourneyMappingReq ->
  Environment.Flow APISuccess
putIncentiveJourneyCohortJourneyUpdate merchantShortId opCity req = do
  validateCampaignAreaPreference merchantShortId opCity req.controlFeatures
  -- An update without controlFeatures keeps the stored ones, and so the lock. With them, the policy is checked first,
  -- then the update runs (it checks the campaign is this merchant's and city's, and the rest of the request) and only
  -- then is the lock saved: a rejected update writes nothing. Should the lock save fail after it, sending the same
  -- update again saves it.
  mbPolicy <- forM req.controlFeatures $ \features -> DPP.validateCampaignPolicy (Mg.parseControlFeatures (Just features))
  res <- LibProvider.putIncentiveJourneyCohortJourneyUpdate mkHandle (ShortId merchantShortId.getShortId) opCity req
  whenJust mbPolicy $ saveCampaignLock merchantShortId opCity req.cohortJourneyMappingId
  CampaignControlsCache.refreshCampaignControls (cast req.cohortJourneyMappingId)
  pure res

-- | The campaign's lock rows: what it locks and at which priority (its controlFeatures only say when).
saveCampaignLock ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.CohortJourneyMapping ->
  Maybe (DDPP.PreferencePolicy, Int) ->
  Environment.Flow ()
saveCampaignLock merchantShortId opCity cjmId mbPolicy = do
  merchant <- SMerchant.findMerchantByShortId (ShortId merchantShortId.getShortId)
  cityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let priority = maybe DPP.defaultCampaignLockPriority snd mbPolicy
      rows = DPP.splitCampaignPolicy . fst <$> mbPolicy
  -- The auto-assign row first: the Campaign row's write marks the campaign's drivers stale, after both are written.
  DPP.saveDriverPrefLock merchant.id cityId DPL.CampaignAutoAssign cjmId.getId priority (snd =<< rows)
  DPP.saveDriverPrefLock merchant.id cityId DPL.Campaign cjmId.getId priority (fst <$> rows)

validateCampaignAreaPreference ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe A.Value ->
  Environment.Flow ()
validateCampaignAreaPreference merchantShortId opCity controlFeatures = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  void $ DAreaPref.campaignAreaPreference merchantOpCityId controlFeatures

getIncentiveJourneyCohortJourneyList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe (Id Dashboard.Common.CohortDetails) ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Common.IncentiveJourneyType ->
  Environment.Flow Common.CohortJourneyMappingListRes
getIncentiveJourneyCohortJourneyList merchantShortId =
  LibProvider.getIncentiveJourneyCohortJourneyList mkHandle (ShortId merchantShortId.getShortId)

postIncentiveJourneyAssign ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.AssignUserToIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyAssign merchantShortId opCity req = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  cityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  now <- getLocalCurrentTime =<< mkHandle.getTimeDiffFromUtc (cast cityId)
  -- Only a new or re-enabled member gets the cells: an active member may have changed them since enrolment.
  -- Read before the upsert, so two concurrent assigns can both write; harmless, the write is idempotent.
  existing <- QUCM.findByUserIdAndCohortMappingId (cast req.driverId) cjmId
  let wasActive = maybe False (\ucm -> ucm.enabled && ucm.validTill >= now) existing
  res <- LibProvider.postIncentiveJourneyAssign mkHandle (ShortId merchantShortId.getShortId) opCity req
  -- An active member is only re-checked like an opt-in, so missing cells of an all-day-hidden campaign still land.
  when req.enabled $
    DAreaPref.applyCampaignAreaPreference (if wasActive then DAreaPref.OnOptIn else DAreaPref.OnEnrolment) cjmId [cast req.driverId]
  pure res
  where
    cjmId = cast req.cohortJourneyMappingId

postIncentiveJourneyOptIn ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.OptInIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyOptIn merchantShortId opCity req = do
  res <- LibProvider.postIncentiveJourneyOptIn mkHandle (ShortId merchantShortId.getShortId) opCity req
  DAreaPref.applyCampaignAreaPreference DAreaPref.OnOptIn (cast req.cohortJourneyMappingId) [cast req.driverId]
  pure res

postIncentiveJourneyUnassign ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UnassignUserFromIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyUnassign merchantShortId =
  LibProvider.postIncentiveJourneyUnassign mkHandle (ShortId merchantShortId.getShortId)

postIncentiveJourneyAssignBulkFromS3 ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DBulkAssign.BulkAssignUserCohortFromS3Req ->
  Environment.Flow Common.BulkAssignUserCohortFromS3Res
postIncentiveJourneyAssignBulkFromS3 merchantShortId opCity =
  LibProvider.postIncentiveJourneyAssignBulkFromS3 mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyAssignBulkFromS3List ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BulkUserCohortMappingRunStatus ->
  Environment.Flow Common.BulkAssignUserCohortFromS3ListRes
getIncentiveJourneyAssignBulkFromS3List merchantShortId opCity =
  LibProvider.getIncentiveJourneyAssignBulkFromS3List mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyUnassignBulkFromS3 ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DBulkAssign.BulkAssignUserCohortFromS3Req ->
  Environment.Flow Common.BulkAssignUserCohortFromS3Res
postIncentiveJourneyUnassignBulkFromS3 merchantShortId opCity =
  LibProvider.postIncentiveJourneyUnassignBulkFromS3 mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyUnassignBulkFromS3List ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BulkUserCohortMappingRunStatus ->
  Environment.Flow Common.BulkAssignUserCohortFromS3ListRes
getIncentiveJourneyUnassignBulkFromS3List merchantShortId opCity =
  LibProvider.getIncentiveJourneyUnassignBulkFromS3List mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyAutoApplyCohortCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateAutoApplyCohortMappingReq ->
  Environment.Flow Common.CreateAutoApplyCohortMappingRes
postIncentiveJourneyAutoApplyCohortCreate merchantShortId =
  LibProvider.postIncentiveJourneyAutoApplyCohortCreate mkHandle (ShortId merchantShortId.getShortId)

putIncentiveJourneyAutoApplyCohortUpdate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateAutoApplyCohortMappingReq ->
  Environment.Flow APISuccess
putIncentiveJourneyAutoApplyCohortUpdate merchantShortId opCity =
  LibProvider.putIncentiveJourneyAutoApplyCohortUpdate mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyAutoApplyCohortList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe DTV.VehicleCategory ->
  Maybe Bool ->
  Environment.Flow Common.AutoApplyCohortMappingListRes
getIncentiveJourneyAutoApplyCohortList merchantShortId opCity =
  LibProvider.getIncentiveJourneyAutoApplyCohortList
    mkHandle
    (ShortId merchantShortId.getShortId)
    opCity
