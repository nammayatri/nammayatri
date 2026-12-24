module Domain.Action.Dashboard.IncentiveJourney.IncentiveJourney
  ( getIncentiveJourneyList,
    postIncentiveJourneyCreate,
    getIncentiveJourneyMilestoneList,
    postIncentiveJourneyMilestoneCreate,
    putIncentiveJourneyMilestoneUpdate,
    getIncentiveJourneyStatsHistory,
    getIncentiveJourneyPersonAssignments,
    postIncentiveJourneyStatsWaiveOff,
    postIncentiveJourneyCohortCreate,
    postIncentiveJourneyCohortJourneyCreate,
    postIncentiveJourneyCohortJourneyRoll,
    putIncentiveJourneyCohortJourneyUpdate,
    getIncentiveJourneyCohortJourneyList,
    postIncentiveJourneyAssign,
    postIncentiveJourneyOptIn,
    postIncentiveJourneyUnassign,
  )
where

import qualified API.Types.RiderPlatform.IncentiveJourney.IncentiveJourney as Common
import qualified Dashboard.Common
import Data.Time (Day)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as Fields
import qualified Domain.Types.RiderConfig as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.Common as IJC
import qualified Lib.IncentiveJourney.Domain.Action.Dashboard.Rider as LibRider
import Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle (ServiceHandle (..))
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as Fields
import qualified Lib.IncentiveJourney.Storage.CachedQueries.Assignment as CQAssignment
import qualified Lib.IncentiveJourney.Storage.CachedQueries.AutoApplyCohortMapping as CQAuto
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourney as CQJourney
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourneyMilestone as CQMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyStatsExtra as QStats
import qualified SharedLogic.IncentiveJourney as SLJourney
import qualified SharedLogic.Merchant as SMerchant
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson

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
        CQMOC.getMerchantOpCityId merchant (Just opCity) <&> cast,
      getJourneys = \mbLimit mbOffset mbJourneyId mbJourneyType ->
        case mbJourneyId of
          Just journeyId -> do
            mbJourney <- CQJourney.findById IJ.RiderActor journeyId
            pure $
              case mbJourney of
                Just j | maybe True (== j.journeyType) mbJourneyType -> [j]
                _ -> []
          Nothing ->
            case mbJourneyType of
              Just jt -> CQJourney.findByJourneyType IJ.RiderActor mbLimit mbOffset jt
              Nothing -> CQJourney.findAll IJ.RiderActor mbLimit mbOffset,
      getJourneysByIds = CQJourney.findByIds IJ.RiderActor,
      getOneJourney = CQJourney.findById IJ.RiderActor,
      getMilestonesByJourneyId = CQMilestone.findByJourneyId IJ.RiderActor,
      clearJourneyCache = CQJourney.clearCache IJ.RiderActor,
      clearMilestoneCacheByJourneyId = CQMilestone.clearCacheByJourneyId IJ.RiderActor,
      clearAssignmentCacheByPersonId = CQAssignment.clearCacheByPersonId IJ.RiderActor,
      clearAssignmentCacheByCohortMappingId = CQAssignment.clearCacheByCohortMappingId IJ.RiderActor,
      clearAutoApplyCacheByMerchantAndCity = CQAuto.clearCacheByMerchantAndCity IJ.RiderActor,
      getTimeDiffFromUtc = \merchantOpCityId -> do
        riderConfig <-
          getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
            >>= fromMaybeM (InvalidRequest "RiderConfig not found")
        pure riderConfig.timeDiffFromUtc,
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
      findStatsByPersonIdCjmAndPeriodKey = QStats.findStatsByPersonCjmAndPeriod,
      waiveDriverMilestone = Nothing,
      inspectOrTriggerStreakEnd = Nothing,
      waiveRiderMilestone =
        Just $ \personId merchantId merchantOpCityId journey cohortJourneyMappingId milestoneId periodKey -> do
          timeDiffFromUtc <- do
            riderConfig <-
              getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
                >>= fromMaybeM (InvalidRequest "RiderConfig not found")
            pure riderConfig.timeDiffFromUtc
          SLJourney.waiveRiderMilestone
            (cast personId)
            (cast merchantId)
            (cast merchantOpCityId)
            timeDiffFromUtc
            journey
            cohortJourneyMappingId
            milestoneId
            periodKey,
      putBulkAssignCsv = Nothing,
      scheduleBulkUpload = Nothing,
      findSpecialLocationNameById = Nothing,
      loadJourneyMilestones = SLJourney.loadJourneyMilestones,
      syncCampaignMembership = Nothing,
      clearCampaignMembership = Nothing,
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
  LibRider.getIncentiveJourneyList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyReq ->
  Environment.Flow Common.CreateIncentiveJourneyRes
postIncentiveJourneyCreate merchantShortId opCity =
  LibRider.postIncentiveJourneyCreate mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyMilestoneList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.IncentiveJourney ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.IncentiveJourneyMilestoneListRes
getIncentiveJourneyMilestoneList merchantShortId opCity =
  LibRider.getIncentiveJourneyMilestoneList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyMilestoneCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyMilestoneReq ->
  Environment.Flow Common.CreateIncentiveJourneyMilestoneRes
postIncentiveJourneyMilestoneCreate merchantShortId opCity =
  LibRider.postIncentiveJourneyMilestoneCreate mkHandle (ShortId merchantShortId.getShortId) opCity

putIncentiveJourneyMilestoneUpdate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateIncentiveJourneyMilestoneReq ->
  Environment.Flow APISuccess
putIncentiveJourneyMilestoneUpdate merchantShortId =
  LibRider.putIncentiveJourneyMilestoneUpdate mkHandle (ShortId merchantShortId.getShortId)

getIncentiveJourneyStatsHistory ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.Person ->
  Maybe (Id Dashboard.Common.IncentiveJourney) ->
  Maybe Int ->
  Maybe Int ->
  Day ->
  Day ->
  Environment.Flow Common.IncentiveJourneyStatsHistoryRes
getIncentiveJourneyStatsHistory merchantShortId opCity =
  LibRider.getIncentiveJourneyStatsHistory mkHandle (ShortId merchantShortId.getShortId) opCity

getIncentiveJourneyPersonAssignments ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id Dashboard.Common.Person ->
  Environment.Flow Common.IncentiveJourneyPersonAssignmentListRes
getIncentiveJourneyPersonAssignments merchantShortId opCity =
  LibRider.getIncentiveJourneyPersonAssignments mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyStatsWaiveOff ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.WaiveIncentiveJourneyMilestoneReq ->
  Environment.Flow APISuccess
postIncentiveJourneyStatsWaiveOff merchantShortId opCity =
  LibRider.postIncentiveJourneyStatsWaiveOff mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCohortCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortDetailsReq ->
  Environment.Flow Common.CreateCohortDetailsRes
postIncentiveJourneyCohortCreate merchantShortId opCity =
  LibRider.postIncentiveJourneyCohortCreate mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyCohortJourneyCreate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortJourneyMappingReq ->
  Environment.Flow Common.CreateCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyCreate merchantShortId =
  LibRider.postIncentiveJourneyCohortJourneyCreate mkHandle (ShortId merchantShortId.getShortId)

postIncentiveJourneyCohortJourneyRoll ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.RollCohortJourneyMappingReq ->
  Environment.Flow Common.RollCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyRoll merchantShortId =
  LibRider.postIncentiveJourneyCohortJourneyRoll mkHandle (ShortId merchantShortId.getShortId)

putIncentiveJourneyCohortJourneyUpdate ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateCohortJourneyMappingReq ->
  Environment.Flow APISuccess
putIncentiveJourneyCohortJourneyUpdate merchantShortId =
  LibRider.putIncentiveJourneyCohortJourneyUpdate mkHandle (ShortId merchantShortId.getShortId)

getIncentiveJourneyCohortJourneyList ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Common.IncentiveJourneyType ->
  Environment.Flow Common.CohortJourneyMappingListRes
getIncentiveJourneyCohortJourneyList merchantShortId opCity =
  LibRider.getIncentiveJourneyCohortJourneyList mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyAssign ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.AssignUserToIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyAssign merchantShortId opCity =
  LibRider.postIncentiveJourneyAssign mkHandle (ShortId merchantShortId.getShortId) opCity

postIncentiveJourneyOptIn ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.OptInIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyOptIn merchantShortId =
  LibRider.postIncentiveJourneyOptIn mkHandle (ShortId merchantShortId.getShortId)

postIncentiveJourneyUnassign ::
  ShortId DM.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UnassignUserFromIncentiveJourneyReq ->
  Environment.Flow APISuccess
postIncentiveJourneyUnassign merchantShortId =
  LibRider.postIncentiveJourneyUnassign mkHandle (ShortId merchantShortId.getShortId)
