module Lib.IncentiveJourney.Domain.Action.Dashboard.Provider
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
    postIncentiveJourneyUnassign,
    postIncentiveJourneyAssignBulkFromS3,
    getIncentiveJourneyAssignBulkFromS3List,
    postIncentiveJourneyUnassignBulkFromS3,
    getIncentiveJourneyUnassignBulkFromS3List,
    postIncentiveJourneyAutoApplyCohortCreate,
    putIncentiveJourneyAutoApplyCohortUpdate,
    getIncentiveJourneyAutoApplyCohortList,
    postIncentiveJourneyOptIn,
  )
where

import qualified API.Types.ProviderPlatform.IncentiveJourney.IncentiveJourney as Common
import qualified Dashboard.Common
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import Data.Time (Day)
import qualified Domain.Types.Trip as DTrip
import qualified Domain.Types.VehicleCategory as DTV
import EulerHS.Prelude hiding (id, sortOn)
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (GenericError (InvalidRequest))
import qualified Kernel.Types.Id as ID
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.Common as IJC
import qualified Lib.IncentiveJourney.Domain.Action.Dashboard.Core as Core
import Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle (ServiceHandle (..))
import qualified Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle as SH
import qualified Lib.IncentiveJourney.Domain.Types.AutoApplyCohortMapping as DAuto
import qualified Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3 as DBulkAssign
import qualified Lib.IncentiveJourney.Domain.Types.BulkUserCohortMappingRun as DBulkRun
import qualified Lib.IncentiveJourney.Domain.Types.CohortDetails as DCD
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as DIJC
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS
import qualified Lib.IncentiveJourney.Evaluation as Evaluation
import qualified Lib.IncentiveJourney.RewardMetadata as RM
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Queries.AutoApplyCohortMappingExtra as QAuto
import qualified Lib.IncentiveJourney.Storage.Queries.BulkUserCohortMappingRunExtra as QBulkRunExtra
import qualified Lib.IncentiveJourney.Storage.Queries.CohortDetailsExtra as QCDExtra
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourney as QJourney
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyMilestone as QMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyMilestoneExtra as QMilestoneExtra
import qualified Text.Read as Read

resolveMerchant ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  m (IJC.MerchantInfo, ID.Id DIJC.MerchantOperatingCity)
resolveMerchant = Core.resolveMerchant

getIncentiveJourneyList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (ID.Id Dashboard.Common.IncentiveJourney) ->
  Maybe Common.IncentiveJourneyType ->
  m Common.IncentiveJourneyListRes
getIncentiveJourneyList handle merchantShortId opCity mbLimit mbOffset mbJourneyId mbJourneyType = do
  allJourneys <-
    Core.listJourneys
      handle
      merchantShortId
      opCity
      mbLimit
      mbOffset
      (ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney <$> mbJourneyId)
      (toDomainJourneyType <$> mbJourneyType)
  pure Common.IncentiveJourneyListRes {journeys = map toJourneyListItem allJourneys}

postIncentiveJourneyCreate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyReq ->
  m Common.CreateIncentiveJourneyRes
postIncentiveJourneyCreate handle merchantShortId opCity req = do
  journeyId <-
    Core.createJourney
      handle
      merchantShortId
      opCity
      req.name
      req.description
      (toDomainJourneyType req.journeyType)
  pure Common.CreateIncentiveJourneyRes {journeyId = ID.cast journeyId}

getIncentiveJourneyMilestoneList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id Dashboard.Common.IncentiveJourney ->
  Maybe Int ->
  Maybe Int ->
  m Common.IncentiveJourneyMilestoneListRes
getIncentiveJourneyMilestoneList handle merchantShortId opCity dashboardJourneyId mbLimit mbOffset = do
  page <-
    Core.listMilestones
      handle
      merchantShortId
      opCity
      (ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney dashboardJourneyId)
      mbLimit
      mbOffset
  pure Common.IncentiveJourneyMilestoneListRes {milestones = map toMilestoneListItem page}

postIncentiveJourneyMilestoneCreate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateIncentiveJourneyMilestoneReq ->
  m Common.CreateIncentiveJourneyMilestoneRes
postIncentiveJourneyMilestoneCreate handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  when (req.conditionValue < 0) $
    throwError (InvalidRequest "conditionValue must be >= 0")
  when (req.order < 0) $
    throwError (InvalidRequest "order must be >= 0")
  when (req.rewardType == Common.SubscriptionWaiveOff) $
    requireSubscriptionWaiveOffConfig req.subscriptionWaiveOff
  let journeyId = ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney req.journeyId
  void $ QJourney.findById journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  let (rewardValue, rewardExpirationAt, rewardMetadataFromSwo) =
        resolveRewardStorage
          (toDomainRewardType req.rewardType)
          req.rewardValue
          req.rewardExpirationAt
          req.subscriptionWaiveOff
      rewardMetadata = rewardMetadataFromSwo <|> req.rewardMetadata
  now <- getCurrentTime
  milestoneId <- generateGUID
  let milestone =
        DIJM.IncentiveJourneyMilestone
          { id = milestoneId,
            journeyId = journeyId,
            name = req.name,
            description = req.description,
            order = req.order,
            conditionType = toDomainConditionType req.conditionType,
            conditionOperator = toDomainConditionOperator req.conditionOperator,
            conditionValue = req.conditionValue,
            evaluation = req.evaluation,
            areaType = toDomainAreaType <$> req.areaType,
            specialLocationIds = req.specialLocationIds,
            tripCategory = req.tripCategory,
            vehicleCategory = req.vehicleCategory,
            serviceTierType = req.serviceTierType,
            rewardType = toDomainRewardType req.rewardType,
            rewardValue = rewardValue,
            rewardExpirationAt = rewardExpirationAt,
            rewardMetadata = rewardMetadata,
            timeBounds = req.timeBounds,
            createdAt = now,
            updatedAt = now,
            merchantId = Just (ID.cast merchant.id),
            merchantOperatingCityId = Just (ID.cast merchantOpCityId)
          }
  validateMilestoneCondition milestone
  validateMilestoneReward milestone
  QMilestone.create milestone
  handle.clearMilestoneCacheByJourneyId journeyId
  pure Common.CreateIncentiveJourneyMilestoneRes {milestoneId = ID.cast milestoneId}

-- | Ops can retune NetOff MG / percent / violation slabs on a live milestone.
-- Condition, order, and rewardType stay fixed. Already-paid stats are not recomputed.
-- Contract: omitted / null 'rewardMetadata' keeps the stored value (no silent slab wipe).
-- Send a full JSON object to replace. Clearing payout slabs for NetOff still requires
-- validateMilestoneReward (rewardValue > 0 or mgAmountSlabs).
putIncentiveJourneyMilestoneUpdate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateIncentiveJourneyMilestoneReq ->
  m APISuccess
putIncentiveJourneyMilestoneUpdate handle merchantShortId opCity req = do
  Core.updateMilestoneRewardMetadata
    handle
    merchantShortId
    opCity
    (ID.cast @Dashboard.Common.IncentiveJourneyMilestone @DIJM.IncentiveJourneyMilestone req.milestoneId)
    req.rewardMetadata
    validateMilestoneReward
  pure Success

---------------------------------------------------------------------------
-- Helpers
---------------------------------------------------------------------------

toJourneyListItem :: DIJ.IncentiveJourney -> Common.IncentiveJourneyListItem
toJourneyListItem journey =
  Common.IncentiveJourneyListItem
    { journeyId = ID.cast journey.id,
      name = journey.name,
      description = journey.description,
      journeyType = toApiJourneyType journey.journeyType,
      createdAt = journey.createdAt,
      updatedAt = journey.updatedAt
    }

toMilestoneListItem :: DIJM.IncentiveJourneyMilestone -> Common.IncentiveJourneyMilestoneListItem
toMilestoneListItem milestone =
  Common.IncentiveJourneyMilestoneListItem
    { milestoneId = ID.cast milestone.id,
      journeyId = ID.cast milestone.journeyId,
      name = milestone.name,
      description = milestone.description,
      order = milestone.order,
      conditionType = toApiConditionType milestone.conditionType,
      conditionOperator = toApiConditionOperator milestone.conditionOperator,
      conditionValue = milestone.conditionValue,
      evaluation = milestone.evaluation,
      areaType = toApiAreaType <$> milestone.areaType,
      specialLocationIds = milestone.specialLocationIds,
      tripCategory = milestone.tripCategory,
      vehicleCategory = milestone.vehicleCategory,
      serviceTierType = milestone.serviceTierType,
      rewardType = toApiRewardType milestone.rewardType,
      rewardValue = milestone.rewardValue,
      rewardExpirationAt = milestone.rewardExpirationAt,
      subscriptionWaiveOff =
        case milestone.rewardType of
          DIJC.SubscriptionWaiveOff ->
            toApiSubscriptionWaiveOffFromStored
              milestone.rewardValue
              milestone.rewardExpirationAt
              milestone.rewardMetadata
          _ -> Nothing,
      rewardMetadata = milestone.rewardMetadata,
      timeBounds = milestone.timeBounds,
      createdAt = milestone.createdAt,
      updatedAt = milestone.updatedAt
    }

validateArea ::
  BeamFlow m r => Maybe DIJM.MilestoneAreaType -> Maybe [Text] -> m ()
validateArea mbAreaType mbSpecialLocationIds =
  case mbAreaType of
    Just DIJM.Pickup -> requireNonEmptySpecialLocationIds
    Just DIJM.Drop -> requireNonEmptySpecialLocationIds
    Just DIJM.PickupDrop -> requireNonEmptySpecialLocationIds
    Just DIJM.Default -> rejectSpecialLocationIds
    Nothing -> rejectSpecialLocationIds
  where
    requireNonEmptySpecialLocationIds =
      when (maybe True null mbSpecialLocationIds) $
        throwError (InvalidRequest "specialLocationIds must be non-empty for Pickup/Drop/PickupDrop areaType")
    rejectSpecialLocationIds =
      when (maybe False (not . null) mbSpecialLocationIds) $
        throwError (InvalidRequest "specialLocationIds must be empty or omitted for Default/Nothing areaType")

isValidTripCategory :: Text -> Bool
isValidTripCategory category =
  category == "SpotRide"
    || any (DTrip.tripCategoryMatches category) categories
  where
    categories = DTrip.OneWay DTrip.MeterRide : mapMaybe Read.readMaybe DTrip.generateTripCategoryShowInstances

validateMilestoneCondition ::
  BeamFlow m r => DIJM.IncentiveJourneyMilestone -> m ()
validateMilestoneCondition milestone = do
  validateArea milestone.areaType milestone.specialLocationIds
  whenJust milestone.tripCategory $ \category -> do
    when (IJ.needsBagEval milestone) $
      throwError (InvalidRequest "tripCategory is only supported for milestones evaluated per ride")
    unless (isValidTripCategory category) $
      throwError (InvalidRequest "Unsupported tripCategory")
  when (milestone.conditionType == DIJM.JSONLogic) $
    case Evaluation.evaluationLogic milestone.evaluation of
      Nothing ->
        throwError (InvalidRequest "JSONLogic conditionType requires evaluation.logic")
      Just _ -> pure ()

-- conditionOperator / conditionValue are ignored for JSONLogic (kept for schema / DB NOT NULL).

validateMilestoneReward ::
  BeamFlow m r => DIJM.IncentiveJourneyMilestone -> m ()
validateMilestoneReward milestone =
  case milestone.rewardType of
    DIJC.Coins ->
      case milestone.rewardValue of
        Just coins | coins > 0 -> pure ()
        Just _ -> throwError (InvalidRequest "Coins milestone requires rewardValue > 0")
        Nothing -> throwError (InvalidRequest "Coins milestone requires rewardValue > 0")
    DIJC.Cash ->
      case milestone.rewardValue of
        Just amount | amount > 0 -> pure ()
        _ -> throwError (InvalidRequest "Cash milestone requires rewardValue > 0")
    DIJC.Coupons ->
      throwError (InvalidRequest "Coupons reward type is not supported")
    DIJC.WalletMoney ->
      throwError (InvalidRequest "WalletMoney reward type is not supported")
    DIJC.SubscriptionWaiveOff ->
      validateStoredSubscriptionWaiveOff
        milestone.rewardValue
        milestone.rewardExpirationAt
        milestone.rewardMetadata
    DIJC.PoolingPriority ->
      throwError (InvalidRequest "PoolingPriority reward type is not supported")
    DIJC.NoReward -> pure ()
    DIJC.NetOffEarnings -> do
      meta <- case milestone.rewardMetadata of
        Nothing -> pure $ RM.parseMilestoneRewardMeta Nothing
        Just v ->
          case RM.decodeMilestoneRewardMeta v of
            Right m -> pure m
            Left _ ->
              throwError (InvalidRequest "rewardMetadata must be valid NetOff metadata JSON")
      -- Slabs replace rewardValue at settle; a negative amount would clamp payout to 0.
      when (any (\s -> s.amount < 0) meta.mgAmountSlabs) $
        throwError (InvalidRequest "NetOffEarnings mgAmountSlabs amounts must be >= 0")
      case milestone.rewardValue of
        Just amount | amount > 0 -> pure ()
        _
          | not (null meta.mgAmountSlabs) -> pure ()
          | otherwise ->
            throwError (InvalidRequest "NetOffEarnings requires rewardValue > 0 or mgAmountSlabs in rewardMetadata")

-- | Validate streak-end fields when streakEndRewardType is set on cohort_journey_mapping.
validateStreakEndRewardOnMapping ::
  BeamFlow m r =>
  Maybe DIJC.MilestoneRewardType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Value ->
  m ()
validateStreakEndRewardOnMapping mbRewardType mbRewardValue mbRewardExpirationAt mbRewardMetadata =
  case mbRewardType of
    Nothing -> pure ()
    Just DIJC.Coins ->
      case mbRewardValue of
        Just coins | coins > 0 -> pure ()
        _ -> throwError (InvalidRequest "Streak-end Coins reward requires streakEndRewardValue > 0")
    Just DIJC.Cash ->
      case mbRewardValue of
        Just amount | amount > 0 -> pure ()
        _ -> throwError (InvalidRequest "Streak-end Cash reward requires streakEndRewardValue > 0")
    Just DIJC.SubscriptionWaiveOff ->
      validateStoredSubscriptionWaiveOff mbRewardValue mbRewardExpirationAt mbRewardMetadata
    Just DIJC.NoReward -> pure ()
    Just DIJC.NetOffEarnings -> do
      meta <- case mbRewardMetadata of
        Nothing -> pure $ RM.parseStreakRewardMeta Nothing
        Just v ->
          case RM.decodeStreakRewardMeta v of
            Right m -> pure m
            Left _ ->
              throwError (InvalidRequest "streakEndRewardMetadata must be valid NetOff streak metadata JSON")
      when (any (\s -> s.amount < 0) meta.mgAmountSlabs) $
        throwError (InvalidRequest "Streak-end NetOffEarnings mgAmountSlabs amounts must be >= 0")
      case mbRewardValue of
        Just amount | amount > 0 -> pure ()
        _
          | not (null meta.mgAmountSlabs) -> pure ()
          | otherwise ->
            throwError (InvalidRequest "Streak-end NetOffEarnings requires streakEndRewardValue > 0 or mgAmountSlabs in metadata")
    Just other -> throwError (InvalidRequest $ show other <> " streak-end reward is not supported yet")

-- | NetOffEarnings on any journey milestone forbids streak-end reward on the CJM
-- (daily MG settle vs periodized/classic streak are mutually exclusive configs).
assertNoStreakRewardWhenJourneyHasNetOffMilestone ::
  BeamFlow m r =>
  ID.Id DIJ.IncentiveJourney ->
  Maybe DIJC.MilestoneRewardType ->
  m ()
assertNoStreakRewardWhenJourneyHasNetOffMilestone journeyId mbStreakRewardType =
  case mbStreakRewardType of
    Nothing -> pure ()
    Just DIJC.NoReward -> pure ()
    Just _ -> do
      milestones <- QMilestone.findByJourneyId Nothing Nothing journeyId
      when (any (\m -> m.rewardType == DIJC.NetOffEarnings) milestones) $
        throwError
          ( InvalidRequest
              "Streak-end reward is not allowed when the journey has a NetOffEarnings milestone"
          )

getIncentiveJourneyStatsHistory ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id Dashboard.Common.Driver ->
  Maybe (ID.Id Dashboard.Common.IncentiveJourney) ->
  Maybe Int ->
  Maybe Int ->
  Day ->
  Day ->
  m Common.IncentiveJourneyStatsHistoryRes
getIncentiveJourneyStatsHistory handle merchantShortId opCity driverId mbJourneyId mbLimit mbOffset fromDate toDate = do
  rows <-
    Core.statsHistory
      handle
      merchantShortId
      opCity
      (ID.cast @Dashboard.Common.Driver @DIJC.Person driverId)
      (ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney <$> mbJourneyId)
      mbLimit
      mbOffset
      fromDate
      toDate
  journeys <- handle.getJourneysByIds (map (.journeyId) rows)
  milestones <- QMilestoneExtra.findByIds (map (.milestoneId) rows)
  cjms <- QCJMExtra.findByIds (mapMaybe (.cohortJourneyMappingId) rows)
  let journeyById = HM.fromList [(journey.id, journey) | journey <- journeys]
      milestoneNameById = HM.fromList [(milestone.id, milestone.name) | milestone <- milestones]
      cjmStartById = HM.fromList [(cjm.id, cjm.startDate) | cjm <- cjms]
  pure Common.IncentiveJourneyStatsHistoryRes {stats = map (toStatsHistoryItem journeyById milestoneNameById cjmStartById) rows}

getIncentiveJourneyDriverAssignments ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id Dashboard.Common.Driver ->
  m Common.IncentiveJourneyDriverAssignmentListRes
getIncentiveJourneyDriverAssignments handle merchantShortId opCity driverId = do
  views <- Core.listAssignmentViews handle merchantShortId opCity (ID.cast @Dashboard.Common.Driver @DIJC.Person driverId)
  pure Common.IncentiveJourneyDriverAssignmentListRes {assignments = map toDriverAssignmentItem views}

getIncentiveJourneyCohortJourneyMembers ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id Dashboard.Common.CohortJourneyMapping ->
  Maybe Common.OptInStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe (ID.Id Dashboard.Common.Driver) ->
  Maybe Int ->
  Maybe Int ->
  m Common.IncentiveJourneyCampaignMembersRes
getIncentiveJourneyCohortJourneyMembers handle merchantShortId opCity cjmId mbOptInStatus mbOptedInFrom mbOptedInTo mbEnabled mbActiveNow mbDriverId mbLimit mbOffset = do
  let flt =
        Core.CampaignMembersFilter
          { optInStatus = toDomainOptInStatus <$> mbOptInStatus,
            optedInFrom = mbOptedInFrom,
            optedInTo = mbOptedInTo,
            enabled = mbEnabled,
            activeNow = mbActiveNow,
            userId = ID.cast @Dashboard.Common.Driver @DIJC.Person <$> mbDriverId,
            limit = mbLimit,
            offset = mbOffset
          }
  (summary, members) <-
    Core.listCampaignMembers
      handle
      merchantShortId
      opCity
      (ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping cjmId)
      flt
  pure
    Common.IncentiveJourneyCampaignMembersRes
      { summary =
          Common.IncentiveJourneyCampaignMembersSummary
            { total = summary.total,
              optedIn = summary.optedIn,
              invited = summary.invited,
              disabled = summary.disabled,
              expired = summary.expired,
              optedInToday = summary.optedInToday,
              optInPeriod = toApiOptInPeriod <$> summary.optInPeriod
            },
        members = map toCampaignMemberItem members
      }

toCampaignMemberItem :: Core.CampaignMemberView -> Common.IncentiveJourneyCampaignMemberItem
toCampaignMemberItem v =
  Common.IncentiveJourneyCampaignMemberItem
    { driverId = ID.cast @DIJC.Person @Dashboard.Common.Driver v.userId,
      optInStatus = toApiOptInStatus v.optInStatus,
      optInPeriod = toApiOptInPeriod <$> v.optInPeriod,
      optedInAt = v.optedInAt,
      optedInBy = v.optedInBy,
      assignedAt = v.assignedAt,
      enabled = v.enabled,
      validTill = v.validTill,
      activeNow = v.activeNow
    }

postIncentiveJourneyStatsWaiveOff ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.WaiveIncentiveJourneyMilestoneReq ->
  m APISuccess
postIncentiveJourneyStatsWaiveOff handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let journeyId = ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney req.journeyId
      cohortJourneyMappingId = ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId
      milestoneId = ID.cast @Dashboard.Common.IncentiveJourneyMilestone @DIJM.IncentiveJourneyMilestone req.milestoneId
      driverId = ID.cast @Dashboard.Common.Driver @DIJC.Person req.driverId
  journey <- QJourney.findById journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  when (T.null req.periodKey) $ throwError (InvalidRequest "periodKey must be non-empty")
  waiveFn <- handle.waiveDriverMilestone & fromMaybeM (InvalidRequest "waiveDriverMilestone not configured")
  waiveFn driverId merchant.id merchantOpCityId journey cohortJourneyMappingId milestoneId req.periodKey
  pure Success

postIncentiveJourneyStreakEndInspect ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.InspectStreakEndRewardReq ->
  m Common.InspectStreakEndRewardRes
postIncentiveJourneyStreakEndInspect handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let driverId = ID.cast @Dashboard.Common.Driver @DIJC.Person req.driverId
      cohortJourneyMappingId = ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId
  when (T.null req.periodKey) $ throwError (InvalidRequest "periodKey must be non-empty")
  cjm <-
    QCJMExtra.findCohortJourneyMappingById cohortJourneyMappingId
      >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == merchant.id && cjm.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  journey <- QJourney.findById cjm.journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  inspectFn <- handle.inspectOrTriggerStreakEnd & fromMaybeM (InvalidRequest "inspectOrTriggerStreakEnd not configured")
  result <- inspectFn driverId merchant.id merchantOpCityId journey cjm req.periodKey req.trigger
  pure $ toInspectStreakEndRes result

toInspectStreakEndRes :: IJ.StreakEndInspectResult -> Common.InspectStreakEndRewardRes
toInspectStreakEndRes r =
  Common.InspectStreakEndRewardRes
    { mode = toApiStreakEndMode r.mode,
      campaignKey = r.campaignKey,
      periodKey = r.periodKey,
      periodDays = r.periodDays,
      sliceStart = r.sliceStart,
      sliceEndExclusive = r.sliceEndExclusive,
      periodKeysChecked = r.periodKeysChecked,
      streakEndRewardType = r.streakEndRewardType,
      streakEndRewardValue = r.streakEndRewardValue,
      expectedPayout = r.expectedPayout,
      milestonePeriodStatuses =
        map
          ( \s ->
              Common.StreakEndMilestonePeriodStatus
                { milestoneId = s.milestoneId,
                  milestoneOrder = s.milestoneOrder,
                  periodKey = s.periodKey,
                  status = s.status
                }
          )
          r.milestonePeriodStatuses,
      eligible = r.eligible,
      verdict = toApiStreakEndVerdict r.verdict,
      triggered = r.triggered,
      awardedAmount = r.awardedAmount
    }

toApiStreakEndMode :: IJ.StreakEndMode -> Common.StreakEndInspectMode
toApiStreakEndMode = \case
  IJ.ClassicFullStreak -> Common.ClassicFullStreak
  IJ.PeriodizedSlice -> Common.PeriodizedSlice

toApiStreakEndVerdict :: IJ.StreakEndVerdict -> Common.StreakEndInspectVerdict
toApiStreakEndVerdict = \case
  IJ.ReadyToAward -> Common.ReadyToAward
  IJ.NotConfigured -> Common.NotConfigured
  IJ.NotSliceEndDay -> Common.NotSliceEndDay
  IJ.SliceIncomplete -> Common.SliceIncomplete
  IJ.SliceNotClosed -> Common.SliceNotClosed
  IJ.NotLastPeriodOfStreak -> Common.NotLastPeriodOfStreak
  IJ.LastMilestoneIncomplete -> Common.LastMilestoneIncomplete
  IJ.PriorPeriodsIncomplete -> Common.PriorPeriodsIncomplete
  IJ.NetOffPayoutZero -> Common.NetOffPayoutZero
  IJ.AwardDispatched -> Common.AwardDispatched
  IJ.AwardSkippedByDispatcher -> Common.AwardSkippedByDispatcher

postIncentiveJourneyCohortCreate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortDetailsReq ->
  m Common.CreateCohortDetailsRes
postIncentiveJourneyCohortCreate _handle _merchantShortId _opCity req = do
  cohort <-
    Core.createCohort
      req.name
      req.category
      req.description
      req.cohortRule
  pure Common.CreateCohortDetailsRes {cohortId = ID.cast cohort.id}

getIncentiveJourneyCohortList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  m Common.CohortDetailsListRes
getIncentiveJourneyCohortList _handle _merchantShortId _opCity mbLimit mbOffset mbCohortName mbCohortCategory = do
  cohorts <- QCDExtra.listWithOptionalNameAndCategory mbLimit mbOffset mbCohortName mbCohortCategory
  pure
    Common.CohortDetailsListRes
      { cohorts =
          map
            ( \c ->
                Common.CohortDetailsListItem
                  { cohortId = ID.cast c.id,
                    name = c.name,
                    category = c.category,
                    description = c.description,
                    cohortRule = c.cohortRule,
                    createdAt = c.createdAt,
                    updatedAt = c.updatedAt
                  }
            )
            cohorts
      }

postIncentiveJourneyCohortJourneyCreate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateCohortJourneyMappingReq ->
  m Common.CreateCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyCreate handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  when (req.streakRange <= 0) $ throwError (InvalidRequest "streakRange must be > 0")
  let journeyId = ID.cast @Dashboard.Common.IncentiveJourney @DIJ.IncentiveJourney req.journeyId
      cohortId = ID.cast @Dashboard.Common.CohortDetails @DCD.CohortDetails req.cohortId
  void $ QCDExtra.findCohortDetailsById cohortId >>= fromMaybeM (InvalidRequest "Cohort not found")
  void $ QJourney.findById journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  when ((toDomainRewardType <$> req.streakEndRewardType) == Just DIJC.SubscriptionWaiveOff && isNothing req.streakEndSubscriptionWaiveOff) $
    throwError (InvalidRequest "streakEndSubscriptionWaiveOff is required when streakEndRewardType is SubscriptionWaiveOff")
  let enabled = fromMaybe True req.enabled
      maxWaiveOffCount = Just (fromMaybe 1 req.maxWaiveOffCount)
  whenJust maxWaiveOffCount $ \n ->
    when (n < 0) $ throwError (InvalidRequest "maxWaiveOffCount must be >= 0")
  let (streakEndRewardValue, streakEndRewardExpirationAt, streakEndRewardMetadataFromSwo) =
        resolveRewardStorage
          (maybe DIJC.NoReward toDomainRewardType req.streakEndRewardType)
          req.streakEndRewardValue
          req.streakEndRewardExpirationAt
          req.streakEndSubscriptionWaiveOff
      streakEndRewardMetadata = streakEndRewardMetadataFromSwo <|> req.streakEndRewardMetadata
  let streakEndRewardType = toDomainRewardType <$> req.streakEndRewardType
  validateStreakEndRewardOnMapping
    streakEndRewardType
    streakEndRewardValue
    streakEndRewardExpirationAt
    streakEndRewardMetadata
  validateNudgePayoutMetadata streakEndRewardMetadata
  assertNoStreakRewardWhenJourneyHasNetOffMilestone journeyId streakEndRewardType
  whenJust req.periodDays $ \d -> do
    when (d <= 0) $ throwError (InvalidRequest "periodDays must be > 0")
    -- Campaign length in days must be divisible by periodDays (Daily journeys: streakRange days).
    when (req.streakRange `mod` d /= 0) $
      throwError (InvalidRequest "periodDays must evenly divide streakRange (campaign day length for Daily)")
  let campaignUserLinkType = Just $ maybe DCJM.Assigned toDomainCampaignUserLinkType req.campaignUserLinkType
      -- Assigned → null cadence; OptIn → request or Daily.
      optInPeriod =
        case fromMaybe DCJM.Assigned campaignUserLinkType of
          DCJM.Assigned -> Nothing
          DCJM.OptIn -> Just $ maybe DCJM.Daily toDomainOptInPeriod req.optInPeriod
      streakMetaWithPeriod =
        RM.injectPeriodDaysIntoStreakMeta req.periodDays streakEndRewardMetadata
  Core.assertNoExistingCohortJourneyMapping (ID.cast merchantOpCityId) cohortId journeyId
  cjm <-
    QCJMExtra.createCohortJourneyMapping
      (ID.cast merchant.id)
      (ID.cast merchantOpCityId)
      cohortId
      journeyId
      req.startDate
      req.streakRange
      enabled
      Nothing
      maxWaiveOffCount
      streakEndRewardType
      streakEndRewardValue
      streakEndRewardExpirationAt
      streakMetaWithPeriod
      campaignUserLinkType
      optInPeriod
      req.controlFeatures
  pure Common.CreateCohortJourneyMappingRes {cohortJourneyMappingId = ID.cast cjm.id}

postIncentiveJourneyCohortJourneyRoll ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.RollCohortJourneyMappingReq ->
  m Common.RollCohortJourneyMappingRes
postIncentiveJourneyCohortJourneyRoll handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let previousId = ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId
  rolled <-
    Core.rollCohortJourneyMapping
      handle
      (ID.cast merchant.id)
      (ID.cast merchantOpCityId)
      previousId
      req.startDate
  pure Common.RollCohortJourneyMappingRes {cohortJourneyMappingId = ID.cast rolled.id}

putIncentiveJourneyCohortJourneyUpdate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateCohortJourneyMappingReq ->
  m APISuccess
putIncentiveJourneyCohortJourneyUpdate handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let cjmId = ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId
  cjm <- QCJMExtra.findCohortJourneyMappingById cjmId >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  void $ QJourney.findById cjm.journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  let clearPeriodDays = req.clearPeriodDays == Just True
      clearMaxWaiveOffCount = req.clearMaxWaiveOffCount == Just True
      clearStreakEndReward = req.clearStreakEndReward == Just True
      startDate = fromMaybe cjm.startDate req.startDate
      streakRange = fromMaybe cjm.streakRange req.streakRange
      enabled = fromMaybe cjm.enabled req.enabled
      maxWaiveOffCount =
        if clearMaxWaiveOffCount
          then Nothing
          else maybe cjm.maxWaiveOffCount Just req.maxWaiveOffCount
      streakEndRewardType =
        if clearStreakEndReward
          then Nothing
          else (toDomainRewardType <$> req.streakEndRewardType) <|> cjm.streakEndRewardType
  whenJust maxWaiveOffCount $ \n ->
    when (n < 0) $ throwError (InvalidRequest "maxWaiveOffCount must be >= 0")
  when (streakEndRewardType == Just DIJC.SubscriptionWaiveOff) $
    requireSubscriptionWaiveOffConfig
      ( req.streakEndSubscriptionWaiveOff
          <|> toApiSubscriptionWaiveOffFromStored
            cjm.streakEndRewardValue
            cjm.streakEndRewardExpirationAt
            cjm.streakEndRewardMetadata
      )
  let (streakEndRewardValue0, streakEndRewardExpirationAt0, streakEndRewardMetadataFromSwo) =
        if clearStreakEndReward
          then (Nothing, Nothing, Nothing)
          else
            resolveRewardStorageUpdate
              (fromMaybe DIJC.NoReward streakEndRewardType)
              cjm.streakEndRewardValue
              cjm.streakEndRewardExpirationAt
              cjm.streakEndRewardMetadata
              req.streakEndRewardValue
              req.streakEndRewardExpirationAt
              req.streakEndSubscriptionWaiveOff
      streakEndRewardValue = if clearStreakEndReward then Nothing else streakEndRewardValue0
      streakEndRewardExpirationAt = if clearStreakEndReward then Nothing else streakEndRewardExpirationAt0
      streakEndRewardMetadata =
        if clearStreakEndReward
          then Nothing
          else streakEndRewardMetadataFromSwo <|> req.streakEndRewardMetadata <|> cjm.streakEndRewardMetadata
  when (streakRange <= 0) $ throwError (InvalidRequest "streakRange must be > 0")
  validateStreakEndRewardOnMapping streakEndRewardType streakEndRewardValue streakEndRewardExpirationAt streakEndRewardMetadata
  validateNudgePayoutMetadata (if clearStreakEndReward then Nothing else req.streakEndRewardMetadata)
  assertNoStreakRewardWhenJourneyHasNetOffMilestone cjm.journeyId streakEndRewardType
  let periodDays =
        if clearPeriodDays
          then Nothing
          else req.periodDays <|> RM.streakMetaPeriodDays streakEndRewardMetadata <|> RM.streakMetaPeriodDays cjm.streakEndRewardMetadata
      controlFeatures = req.controlFeatures <|> cjm.controlFeatures
      campaignUserLinkType = (toDomainCampaignUserLinkType <$> req.campaignUserLinkType) <|> cjm.campaignUserLinkType
      optInPeriod =
        case fromMaybe DCJM.Assigned campaignUserLinkType of
          DCJM.Assigned -> Nothing
          DCJM.OptIn ->
            Just $
              fromMaybe DCJM.Daily $
                (toDomainOptInPeriod <$> req.optInPeriod) <|> cjm.optInPeriod
      streakMetaFinal =
        if clearPeriodDays
          then RM.replacePeriodDaysInStreakMeta Nothing streakEndRewardMetadata
          else RM.injectPeriodDaysIntoStreakMeta periodDays streakEndRewardMetadata
  whenJust periodDays $ \d -> do
    when (d <= 0) $ throwError (InvalidRequest "periodDays must be > 0")
    when (streakRange `mod` d /= 0) $
      throwError (InvalidRequest "periodDays must evenly divide streakRange")
  void $
    QCJMExtra.updateCohortJourneyMappingFields
      cjm{DCJM.startDate = startDate,
          DCJM.streakRange = streakRange,
          DCJM.enabled = enabled,
          DCJM.maxWaiveOffCount = maxWaiveOffCount,
          DCJM.streakEndRewardType = streakEndRewardType,
          DCJM.streakEndRewardValue = streakEndRewardValue,
          DCJM.streakEndRewardExpirationAt = streakEndRewardExpirationAt,
          DCJM.streakEndRewardMetadata = streakMetaFinal,
          DCJM.campaignUserLinkType = campaignUserLinkType,
          DCJM.optInPeriod = optInPeriod,
          DCJM.controlFeatures = controlFeatures
         }
  handle.clearAssignmentCacheByCohortMappingId cjmId
  pure Success

getIncentiveJourneyCohortJourneyList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe (ID.Id Dashboard.Common.CohortDetails) ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Common.IncentiveJourneyType ->
  m Common.CohortJourneyMappingListRes
getIncentiveJourneyCohortJourneyList handle merchantShortId opCity mbLimit mbOffset mbCohortName mbCohortId mbCohortCategory mbIsActive mbJourneyType = do
  rows <-
    Core.listCohortJourneyRows
      handle
      merchantShortId
      opCity
      mbLimit
      mbOffset
      (ID.cast @Dashboard.Common.CohortDetails @DCD.CohortDetails <$> mbCohortId)
      mbCohortName
      mbCohortCategory
      (toDomainJourneyType <$> mbJourneyType)
      mbIsActive
  pure Common.CohortJourneyMappingListRes {mappings = map (\(cjm, cohort, journey) -> toCohortJourneyMappingListItem cjm cohort journey) rows}

toCohortJourneyMappingListItem :: DCJM.CohortJourneyMapping -> DCD.CohortDetails -> DIJ.IncentiveJourney -> Common.CohortJourneyMappingListItem
toCohortJourneyMappingListItem cjm cohort journey =
  let journeyType = journey.journeyType
   in Common.CohortJourneyMappingListItem
        { cohortJourneyMappingId = ID.cast cjm.id,
          merchantId = cjm.merchantId.getId,
          merchantOperatingCityId = cjm.merchantOperatingCityId.getId,
          cohortId = ID.cast cjm.cohortId,
          cohortName = cohort.name,
          cohortCategory = cohort.category,
          cohortRule = cohort.cohortRule,
          journeyId = ID.cast cjm.journeyId,
          journeyName = journey.name,
          isActive = cjm.enabled,
          journeyType = toApiJourneyType journeyType,
          campaignUserLinkType = toApiCampaignUserLinkType (fromMaybe DCJM.Assigned cjm.campaignUserLinkType),
          optInPeriod = toApiOptInPeriod <$> IJ.listOptInPeriod cjm,
          controlFeatures = cjm.controlFeatures,
          periodDays = RM.streakMetaPeriodDays cjm.streakEndRewardMetadata,
          maxWaiveOffCount = cjm.maxWaiveOffCount,
          startDate = cjm.startDate,
          endDate = IJ.displayStreakEndDate cjm.startDate cjm.streakRange journeyType,
          streakRange = cjm.streakRange,
          parentId = ID.cast <$> cjm.parentId,
          streakEndRewardType = toApiRewardType <$> cjm.streakEndRewardType,
          streakEndRewardValue = cjm.streakEndRewardValue,
          streakEndRewardExpirationAt = cjm.streakEndRewardExpirationAt,
          streakEndSubscriptionWaiveOff =
            case cjm.streakEndRewardType of
              Just DIJC.SubscriptionWaiveOff ->
                toApiSubscriptionWaiveOffFromStored
                  cjm.streakEndRewardValue
                  cjm.streakEndRewardExpirationAt
                  cjm.streakEndRewardMetadata
              _ -> Nothing,
          streakEndRewardMetadata = cjm.streakEndRewardMetadata,
          createdAt = cjm.createdAt,
          updatedAt = cjm.updatedAt
        }

postIncentiveJourneyAssign ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.AssignUserToIncentiveJourneyReq ->
  m APISuccess
postIncentiveJourneyAssign handle merchantShortId opCity req = do
  Core.assignUser
    handle
    merchantShortId
    opCity
    (ID.cast @Dashboard.Common.Driver @DIJC.Person req.driverId)
    (ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId)
    req.enabled
    req.validTill
    "Driver not found"
    "Driver does not belong to this merchant/city"
  pure Success

postIncentiveJourneyOptIn ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.OptInIncentiveJourneyReq ->
  m APISuccess
postIncentiveJourneyOptIn handle merchantShortId opCity req = do
  Core.optInUser
    handle
    merchantShortId
    opCity
    (ID.cast @Dashboard.Common.Driver @DIJC.Person req.driverId)
    (ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId)
    (toDomainOptInPeriod <$> req.optInPeriod)
    req.validTill
    (fromMaybe "dashboard" req.optedInBy)
    "Driver not found"
    "Driver does not belong to this merchant/city"
  pure Success

postIncentiveJourneyUnassign ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UnassignUserFromIncentiveJourneyReq ->
  m APISuccess
postIncentiveJourneyUnassign handle merchantShortId opCity req = do
  Core.unassignUser
    handle
    merchantShortId
    opCity
    (ID.cast @Dashboard.Common.Driver @DIJC.Person req.driverId)
    (ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId)
    "Driver not found"
    "Driver does not belong to this merchant/city"
  pure Success

postIncentiveJourneyAssignBulkFromS3 ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DBulkAssign.BulkAssignUserCohortFromS3Req ->
  m Common.BulkAssignUserCohortFromS3Res
postIncentiveJourneyAssignBulkFromS3 handle merchantShortId opCity req =
  scheduleBulkUserCohortFromS3 handle merchantShortId opCity req DBulkRun.Assign

postIncentiveJourneyUnassignBulkFromS3 ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DBulkAssign.BulkAssignUserCohortFromS3Req ->
  m Common.BulkAssignUserCohortFromS3Res
postIncentiveJourneyUnassignBulkFromS3 handle merchantShortId opCity req =
  scheduleBulkUserCohortFromS3 handle merchantShortId opCity req DBulkRun.Unassign

scheduleBulkUserCohortFromS3 ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DBulkAssign.BulkAssignUserCohortFromS3Req ->
  DBulkRun.BulkUserCohortMappingOperation ->
  m Common.BulkAssignUserCohortFromS3Res
scheduleBulkUserCohortFromS3 handle merchantShortId opCity req operation = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  when (T.null (T.strip req.s3FilePath)) $
    throwError (InvalidRequest "s3FilePath must not be empty")
  when (null req.file) $
    throwError (InvalidRequest "csv file must not be empty")
  now <- getCurrentTime
  when (req.scheduledAt < now) $
    throwError (InvalidRequest "scheduledAt must be now or in the future")
  let batchSize = SH.clampBatchSize $ fromMaybe SH.defaultBatchSize req.batchSize
      delaySecs = max 0 $ fromMaybe SH.defaultRescheduleDelaySeconds req.rescheduleDelaySeconds
      s3Path = T.strip req.s3FilePath
      operationText = bulkOperationToText operation
  uploadFn <- handle.putBulkAssignCsv & fromMaybeM (InvalidRequest "csv upload not configured")
  uploadFn s3Path req.file
  runIdText <- generateGUIDText
  let runId = ID.Id runIdText
  -- Domain run row first so list API can show the schedule even before the first tick.
  QBulkRunExtra.createRun $
    DBulkRun.BulkUserCohortMappingRun
      { id = runId,
        merchantId = ID.cast merchant.id,
        merchantOperatingCityId = ID.cast merchantOpCityId,
        s3FilePath = s3Path,
        scheduledAt = req.scheduledAt,
        status = DBulkRun.Scheduled,
        operationType = Just operation,
        fileOffset = 0,
        batchSize = batchSize,
        rescheduleDelaySeconds = delaySecs,
        totalRows = Nothing,
        rowsInserted = 0,
        rowsSkipped = 0,
        currentSchedulerJobId = Nothing,
        errorMessage = Nothing,
        createdAt = now,
        updatedAt = now
      }
  scheduleFn <- handle.scheduleBulkUpload & fromMaybeM (InvalidRequest "scheduleBulkUpload not configured")
  scheduleFn merchant.id merchantOpCityId s3Path req.scheduledAt batchSize delaySecs runIdText operationText
  pure
    Common.BulkAssignUserCohortFromS3Res
      { runId = runIdText,
        scheduledAt = req.scheduledAt,
        status = Common.Scheduled,
        offset = 0,
        batchSize = batchSize,
        rescheduleDelaySeconds = delaySecs
      }

getIncentiveJourneyAssignBulkFromS3List ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BulkUserCohortMappingRunStatus ->
  m Common.BulkAssignUserCohortFromS3ListRes
getIncentiveJourneyAssignBulkFromS3List handle merchantShortId opCity mbLimit mbOffset mbStatus =
  listBulkUserCohortFromS3 handle merchantShortId opCity mbLimit mbOffset mbStatus (Just DBulkRun.Assign)

getIncentiveJourneyUnassignBulkFromS3List ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BulkUserCohortMappingRunStatus ->
  m Common.BulkAssignUserCohortFromS3ListRes
getIncentiveJourneyUnassignBulkFromS3List handle merchantShortId opCity mbLimit mbOffset mbStatus =
  listBulkUserCohortFromS3 handle merchantShortId opCity mbLimit mbOffset mbStatus (Just DBulkRun.Unassign)

listBulkUserCohortFromS3 ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BulkUserCohortMappingRunStatus ->
  Maybe DBulkRun.BulkUserCohortMappingOperation ->
  m Common.BulkAssignUserCohortFromS3ListRes
listBulkUserCohortFromS3 handle merchantShortId opCity mbLimit mbOffset mbStatus mbOperation = do
  (_merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let limitVal = Just $ fromMaybe 20 mbLimit
      offsetVal = Just $ fromMaybe 0 mbOffset
  runs <-
    QBulkRunExtra.findByMerchantOperatingCityIdAndMaybeStatusAndOperation
      limitVal
      offsetVal
      (ID.cast merchantOpCityId)
      (toDomainBulkRunStatus <$> mbStatus)
      mbOperation
  pure
    Common.BulkAssignUserCohortFromS3ListRes
      { runs = map toBulkAssignListItem runs
      }

toBulkAssignListItem :: DBulkRun.BulkUserCohortMappingRun -> Common.BulkAssignUserCohortFromS3ListItem
toBulkAssignListItem run =
  Common.BulkAssignUserCohortFromS3ListItem
    { runId = ID.getId run.id,
      s3FilePath = run.s3FilePath,
      scheduledAt = run.scheduledAt,
      status = toApiBulkRunStatus run.status,
      operationType = bulkOperationToText <$> run.operationType,
      offset = run.fileOffset,
      batchSize = run.batchSize,
      rescheduleDelaySeconds = run.rescheduleDelaySeconds,
      totalRows = run.totalRows,
      rowsInserted = run.rowsInserted,
      rowsSkipped = run.rowsSkipped,
      currentSchedulerJobId = run.currentSchedulerJobId,
      errorMessage = run.errorMessage,
      createdAt = run.createdAt,
      updatedAt = run.updatedAt
    }

bulkOperationToText :: DBulkRun.BulkUserCohortMappingOperation -> Text
bulkOperationToText = \case
  DBulkRun.Assign -> "Assign"
  DBulkRun.Unassign -> "Unassign"

toApiBulkRunStatus :: DBulkRun.BulkUserCohortMappingRunStatus -> Common.BulkUserCohortMappingRunStatus
toApiBulkRunStatus = \case
  DBulkRun.Scheduled -> Common.Scheduled
  DBulkRun.Running -> Common.Running
  DBulkRun.Succeeded -> Common.Succeeded
  DBulkRun.Failed -> Common.Failed
  DBulkRun.Cancelled -> Common.Cancelled

toDomainBulkRunStatus :: Common.BulkUserCohortMappingRunStatus -> DBulkRun.BulkUserCohortMappingRunStatus
toDomainBulkRunStatus status = case status of
  Common.Scheduled -> DBulkRun.Scheduled
  Common.Running -> DBulkRun.Running
  Common.Succeeded -> DBulkRun.Succeeded
  Common.Failed -> DBulkRun.Failed
  Common.Cancelled -> DBulkRun.Cancelled

toDriverAssignmentItem :: Core.AssignmentView -> Common.IncentiveJourneyDriverAssignmentItem
toDriverAssignmentItem assignmentView =
  Common.IncentiveJourneyDriverAssignmentItem
    { cohortId = ID.cast assignmentView.cohortId,
      cohortName = assignmentView.cohortName,
      cohortCategory = assignmentView.cohortCategory,
      cohortJourneyMappingId = ID.cast assignmentView.cohortJourneyMappingId,
      journeyId = ID.cast assignmentView.journeyId,
      journeyName = assignmentView.journeyName,
      journeyType = toApiJourneyType assignmentView.journeyType,
      controlFeatures = assignmentView.controlFeatures,
      enabled = assignmentView.enabled,
      userEnabled = assignmentView.userEnabled,
      campaignUserLinkType = toApiCampaignUserLinkType assignmentView.campaignUserLinkType,
      optInStatus = toApiOptInStatus assignmentView.optInStatus,
      optedInAt = assignmentView.optedInAt,
      startDate = assignmentView.startDate,
      endDate = assignmentView.endDate,
      streakRange = assignmentView.streakRange,
      assignedAt = assignmentView.assignedAt
    }

toStatsHistoryItem ::
  HM.HashMap (ID.Id DIJ.IncentiveJourney) DIJ.IncentiveJourney ->
  HM.HashMap (ID.Id DIJM.IncentiveJourneyMilestone) (Maybe Text) ->
  HM.HashMap (ID.Id DCJM.CohortJourneyMapping) UTCTime ->
  DIJS.IncentiveJourneyStats ->
  Common.IncentiveJourneyStatsHistoryItem
toStatsHistoryItem journeyById milestoneNameById cjmStartById stats =
  let mbJourney = HM.lookup stats.journeyId journeyById
      periodEndExclusive =
        case stats.cohortJourneyMappingId >>= \cjmId -> HM.lookup cjmId cjmStartById of
          Just startDate -> IJ.periodExclusiveEndFromKeyForCampaign startDate stats.periodKey
          Nothing -> IJ.periodExclusiveEndFromKey stats.periodKey
   in Common.IncentiveJourneyStatsHistoryItem
        { statsId = stats.id.getId,
          driverId = ID.cast stats.personId,
          journeyId = ID.cast stats.journeyId,
          journeyName = maybe stats.journeyId.getId (.name) mbJourney,
          cohortJourneyMappingId = ID.cast <$> stats.cohortJourneyMappingId,
          campaignUserLinkType = toApiCampaignUserLinkType (fromMaybe DCJM.Assigned stats.campaignUserLinkType),
          milestoneId = ID.cast stats.milestoneId,
          milestoneName = join (HM.lookup stats.milestoneId milestoneNameById),
          periodKey = stats.periodKey,
          periodEndExclusive = periodEndExclusive,
          conditionType = toApiConditionType stats.conditionType,
          conditionValue = stats.conditionValue,
          currentValue = stats.currentValue,
          currentMetrics = stats.currentMetrics,
          status = toApiStatus stats.status,
          rewardType = toApiRewardType stats.rewardType,
          rewardValue = stats.rewardValue,
          rewardedAmount = stats.rewardedAmount,
          createdAt = stats.createdAt,
          updatedAt = stats.updatedAt
        }

toDomainJourneyType :: Common.IncentiveJourneyType -> DIJ.IncentiveJourneyType
toDomainJourneyType = \case
  Common.Daily -> DIJ.Daily
  Common.Weekly -> DIJ.Weekly
  Common.Monthly -> DIJ.Monthly

toApiJourneyType :: DIJ.IncentiveJourneyType -> Common.IncentiveJourneyType
toApiJourneyType = \case
  DIJ.Daily -> Common.Daily
  DIJ.Weekly -> Common.Weekly
  DIJ.Monthly -> Common.Monthly

toApiStatus :: DIJS.JourneyMilestoneStatus -> Common.JourneyMilestoneStatus
toApiStatus = \case
  DIJS.NotStarted -> Common.NotStarted
  DIJS.InProgress -> Common.InProgress
  DIJS.Completed -> Common.Completed
  DIJS.Rewarded -> Common.Rewarded
  DIJS.WaivedOff -> Common.WaivedOff
  DIJS.RewardPending -> Common.RewardPending
  DIJS.Disqualified -> Common.Disqualified

toDomainCampaignUserLinkType :: Common.CampaignUserLinkType -> DCJM.CampaignUserLinkType
toDomainCampaignUserLinkType = \case
  Common.Assigned -> DCJM.Assigned
  Common.OptIn -> DCJM.OptIn

toApiCampaignUserLinkType :: DCJM.CampaignUserLinkType -> Common.CampaignUserLinkType
toApiCampaignUserLinkType = \case
  DCJM.Assigned -> Common.Assigned
  DCJM.OptIn -> Common.OptIn

toApiOptInStatus :: Core.AssignmentOptInStatus -> Common.OptInStatus
toApiOptInStatus = \case
  Core.NotRequired -> Common.NotRequired
  Core.Pending -> Common.Pending
  Core.OptedIn -> Common.OptedIn

toDomainOptInStatus :: Common.OptInStatus -> Core.AssignmentOptInStatus
toDomainOptInStatus = \case
  Common.NotRequired -> Core.NotRequired
  Common.Pending -> Core.Pending
  Common.OptedIn -> Core.OptedIn

toDomainOptInPeriod :: Common.OptInPeriod -> DCJM.OptInPeriod
toDomainOptInPeriod = \case
  Common.OptInDaily -> DCJM.Daily
  Common.OptInWeekly -> DCJM.Weekly

toApiOptInPeriod :: DCJM.OptInPeriod -> Common.OptInPeriod
toApiOptInPeriod = \case
  DCJM.Daily -> Common.OptInDaily
  DCJM.Weekly -> Common.OptInWeekly

toDomainConditionType :: Common.MilestoneConditionType -> DIJM.MilestoneConditionType
toDomainConditionType = \case
  Common.RideCompleted -> DIJM.RideCompleted
  Common.Earnings -> DIJM.Earnings
  Common.Distance -> DIJM.Distance
  Common.RideDuration -> DIJM.RideDuration
  Common.BookingTicket -> DIJM.BookingTicket
  Common.CancellationRate -> DIJM.CancellationRate
  Common.AcceptanceRate -> DIJM.AcceptanceRate
  Common.OnlineMinutes -> DIJM.OnlineMinutes
  Common.JSONLogic -> DIJM.JSONLogic

toApiConditionType :: DIJM.MilestoneConditionType -> Common.MilestoneConditionType
toApiConditionType = \case
  DIJM.RideCompleted -> Common.RideCompleted
  DIJM.Earnings -> Common.Earnings
  DIJM.Distance -> Common.Distance
  DIJM.RideDuration -> Common.RideDuration
  DIJM.BookingTicket -> Common.BookingTicket
  DIJM.CancellationRate -> Common.CancellationRate
  DIJM.AcceptanceRate -> Common.AcceptanceRate
  DIJM.OnlineMinutes -> Common.OnlineMinutes
  DIJM.JSONLogic -> Common.JSONLogic

toDomainAreaType :: Common.MilestoneAreaType -> DIJM.MilestoneAreaType
toDomainAreaType = \case
  Common.Default -> DIJM.Default
  Common.Pickup -> DIJM.Pickup
  Common.Drop -> DIJM.Drop
  Common.PickupDrop -> DIJM.PickupDrop

toApiAreaType :: DIJM.MilestoneAreaType -> Common.MilestoneAreaType
toApiAreaType = \case
  DIJM.Default -> Common.Default
  DIJM.Pickup -> Common.Pickup
  DIJM.Drop -> Common.Drop
  DIJM.PickupDrop -> Common.PickupDrop

toDomainConditionOperator :: Common.MilestoneConditionOperator -> DIJM.MilestoneConditionOperator
toDomainConditionOperator = \case
  Common.GTE -> DIJM.GTE
  Common.GT -> DIJM.GT
  Common.EQ -> DIJM.EQ
  Common.LTE -> DIJM.LTE
  Common.LT -> DIJM.LT

toApiConditionOperator :: DIJM.MilestoneConditionOperator -> Common.MilestoneConditionOperator
toApiConditionOperator = \case
  DIJM.GTE -> Common.GTE
  DIJM.GT -> Common.GT
  DIJM.EQ -> Common.EQ
  DIJM.LTE -> Common.LTE
  DIJM.LT -> Common.LT

toDomainRewardType :: Common.MilestoneRewardType -> DIJC.MilestoneRewardType
toDomainRewardType = \case
  Common.Coins -> DIJC.Coins
  Common.Cash -> DIJC.Cash
  Common.Coupons -> DIJC.Coupons
  Common.WalletMoney -> DIJC.WalletMoney
  Common.SubscriptionWaiveOff -> DIJC.SubscriptionWaiveOff
  Common.PoolingPriority -> DIJC.PoolingPriority
  Common.NoReward -> DIJC.NoReward
  Common.NetOffEarnings -> DIJC.NetOffEarnings

toApiRewardType :: DIJC.MilestoneRewardType -> Common.MilestoneRewardType
toApiRewardType = \case
  DIJC.Coins -> Common.Coins
  DIJC.Cash -> Common.Cash
  DIJC.Coupons -> Common.Coupons
  DIJC.WalletMoney -> Common.WalletMoney
  DIJC.SubscriptionWaiveOff -> Common.SubscriptionWaiveOff
  DIJC.PoolingPriority -> Common.PoolingPriority
  DIJC.NoReward -> Common.NoReward
  DIJC.NetOffEarnings -> Common.NetOffEarnings

requireSubscriptionWaiveOffConfig ::
  BeamFlow m r => Maybe Common.SubscriptionWaiveOffConfig -> m ()
requireSubscriptionWaiveOffConfig = \case
  Nothing -> throwError (InvalidRequest "subscriptionWaiveOff is required when rewardType is SubscriptionWaiveOff")
  Just cfg -> validateSubscriptionWaiveOffConfig cfg

validateSubscriptionWaiveOffConfig ::
  BeamFlow m r => Common.SubscriptionWaiveOffConfig -> m ()
validateSubscriptionWaiveOffConfig cfg = do
  when (cfg.percentage <= 0 || cfg.percentage > 100) $
    throwError (InvalidRequest "subscription waive-off percentage must be between 1 and 100")
  when (cfg.daysValidFor <= 0) $
    throwError (InvalidRequest "subscription waive-off daysValidFor must be > 0")
  unless (isValidSubscriptionServiceName cfg.serviceName) $
    throwError (InvalidRequest "subscription waive-off serviceName must be YATRI_SUBSCRIPTION, PREPAID_SUBSCRIPTION, YATRI_RENTAL, or DASHCAM_RENTAL_<provider>")
  unless (cfg.waiveOffMode `elem` ["WITH_OFFER", "WITHOUT_OFFER"]) $
    throwError (InvalidRequest "subscription waive-off waiveOffMode must be WITH_OFFER or WITHOUT_OFFER")

-- | When streakEndRewardMetadata looks like a nudge payout config (has payoutAmountPerKm /
-- bufferDistanceKm keys), validate that the values are in range.
-- A metadata JSON that contains neither key is silently skipped (it belongs to another reward type).
validateNudgePayoutMetadata :: BeamFlow m r => Maybe Value -> m ()
validateNudgePayoutMetadata Nothing = pure ()
validateNudgePayoutMetadata (Just v) = do
  let parsed =
        A.parseMaybe
          ( A.withObject "nudge payout check" $ \o ->
              (,,)
                <$> (o A..:? "payoutAmountPerKm" :: A.Parser (Maybe Double))
                <*> (o A..:? "bufferDistanceKm" :: A.Parser (Maybe Double))
                <*> (o A..:? "maxDeadKm" :: A.Parser (Maybe Double))
          )
          v
  case parsed of
    Just (mbAmt, mbBuf, mbDead)
      | isJust mbAmt || isJust mbBuf -> do
        case mbAmt of
          Just amt | amt > 0 -> pure ()
          Just _ -> throwError (InvalidRequest "streakEndRewardMetadata.payoutAmountPerKm must be > 0")
          Nothing -> throwError (InvalidRequest "streakEndRewardMetadata.payoutAmountPerKm is required when bufferDistanceKm is set")
        case mbBuf of
          Just buf | buf >= 0 -> pure ()
          Just _ -> throwError (InvalidRequest "streakEndRewardMetadata.bufferDistanceKm must be >= 0")
          Nothing -> throwError (InvalidRequest "streakEndRewardMetadata.bufferDistanceKm is required when payoutAmountPerKm is set")
        whenJust mbDead $ \dead ->
          when (dead < 0) $
            throwError (InvalidRequest "streakEndRewardMetadata.maxDeadKm must be >= 0")
    _ -> pure ()

-- | Validate SWO stored as rewardValue + rewardExpirationAt + rewardMetadata.
validateStoredSubscriptionWaiveOff ::
  BeamFlow m r => Maybe Int -> Maybe Int -> Maybe Value -> m ()
validateStoredSubscriptionWaiveOff mbPercentage mbDaysValidFor mbMetadata =
  case IJ.mkSubscriptionWaiveOffSpec mbPercentage mbDaysValidFor mbMetadata of
    Nothing ->
      throwError (InvalidRequest "SubscriptionWaiveOff requires rewardValue (percentage), rewardExpirationAt (daysValidFor), and rewardMetadata {serviceName, waiveOffMode}")
    Just spec ->
      validateSubscriptionWaiveOffConfig
        Common.SubscriptionWaiveOffConfig
          { percentage = spec.percentage,
            daysValidFor = spec.daysValidFor,
            serviceName = spec.serviceName,
            waiveOffMode = spec.waiveOffMode
          }

toApiSubscriptionWaiveOffFromStored :: Maybe Int -> Maybe Int -> Maybe Value -> Maybe Common.SubscriptionWaiveOffConfig
toApiSubscriptionWaiveOffFromStored mbPercentage mbDaysValidFor mbMetadata =
  fmap
    ( \spec ->
        Common.SubscriptionWaiveOffConfig
          { percentage = spec.percentage,
            daysValidFor = spec.daysValidFor,
            serviceName = spec.serviceName,
            waiveOffMode = spec.waiveOffMode
          }
    )
    (IJ.mkSubscriptionWaiveOffSpec mbPercentage mbDaysValidFor mbMetadata)

resolveRewardStorage ::
  DIJC.MilestoneRewardType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.SubscriptionWaiveOffConfig ->
  (Maybe Int, Maybe Int, Maybe Value)
resolveRewardStorage rewardType mbValue mbExpiration mbWaive =
  case rewardType of
    DIJC.SubscriptionWaiveOff ->
      case mbWaive of
        Just cfg ->
          ( Just cfg.percentage,
            Just cfg.daysValidFor,
            Just $ IJ.encodeSubscriptionWaiveOffMetadata cfg.serviceName cfg.waiveOffMode
          )
        Nothing -> (mbValue, mbExpiration, Nothing)
    _ -> (mbValue, mbExpiration, Nothing)

resolveRewardStorageUpdate ::
  DIJC.MilestoneRewardType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Value ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.SubscriptionWaiveOffConfig ->
  (Maybe Int, Maybe Int, Maybe Value)
resolveRewardStorageUpdate rewardType existingValue existingExpiration existingMetadata mbValue mbExpiration mbWaive =
  case rewardType of
    DIJC.SubscriptionWaiveOff ->
      case mbWaive of
        Just cfg ->
          ( Just cfg.percentage,
            Just cfg.daysValidFor,
            Just $ IJ.encodeSubscriptionWaiveOffMetadata cfg.serviceName cfg.waiveOffMode
          )
        Nothing ->
          ( mbValue <|> existingValue,
            mbExpiration <|> existingExpiration,
            existingMetadata
          )
    _ ->
      ( mbValue <|> existingValue,
        mbExpiration <|> existingExpiration,
        Nothing
      )

postIncentiveJourneyAutoApplyCohortCreate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.CreateAutoApplyCohortMappingReq ->
  m Common.CreateAutoApplyCohortMappingRes
postIncentiveJourneyAutoApplyCohortCreate handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let cjmId = ID.cast @Dashboard.Common.CohortJourneyMapping @DCJM.CohortJourneyMapping req.cohortJourneyMappingId
  cjm <- QCJMExtra.findCohortJourneyMappingById cjmId >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  mbExisting <- QAuto.findByCohortJourneyMappingIdAndVehicleCategory cjmId req.vehicleCategory
  when (isJust mbExisting) $
    throwError (InvalidRequest "Auto apply cohort mapping already exists for this cohort journey mapping and vehicle category")
  row <-
    QAuto.createAutoApplyCohortMapping
      cjmId
      (ID.cast merchant.id)
      (ID.cast merchantOpCityId)
      req.vehicleCategory
      req.allowIfNoMapping
      req.enabled
  handle.clearAutoApplyCacheByMerchantAndCity (ID.cast merchant.id) (ID.cast merchantOpCityId) [req.vehicleCategory]
  pure Common.CreateAutoApplyCohortMappingRes {autoApplyCohortMappingId = ID.cast row.id}

putIncentiveJourneyAutoApplyCohortUpdate ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateAutoApplyCohortMappingReq ->
  m APISuccess
putIncentiveJourneyAutoApplyCohortUpdate handle merchantShortId opCity req = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let rowId = ID.cast @Dashboard.Common.AutoApplyCohortMapping @DAuto.AutoApplyCohortMapping req.autoApplyCohortMappingId
  row <- QAuto.findAutoApplyCohortMappingById rowId >>= fromMaybeM (InvalidRequest "Auto apply cohort mapping not found")
  unless (row.merchantId == ID.cast merchant.id && row.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Auto apply cohort mapping does not belong to this merchant/city")
  cjm <-
    QCJMExtra.findCohortJourneyMappingById row.cohortJourneyMappingId
      >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  vehicleCategory <- case (req.allVehicleCategories, req.vehicleCategory) of
    (Just True, Just _) ->
      throwError (InvalidRequest "Set either vehicleCategory or allVehicleCategories, not both")
    (Just True, _) -> pure Nothing
    (_, Just category) -> pure (Just category)
    _ -> pure row.vehicleCategory
  let allowIfNoMapping = fromMaybe row.allowIfNoMapping req.allowIfNoMapping
      enabled = fromMaybe row.enabled req.enabled
  when (vehicleCategory /= row.vehicleCategory) $ do
    mbExisting <- QAuto.findByCohortJourneyMappingIdAndVehicleCategory row.cohortJourneyMappingId vehicleCategory
    when (maybe False (\existing -> existing.id /= row.id) mbExisting) $
      throwError (InvalidRequest "Auto apply cohort mapping already exists for this cohort journey mapping and vehicle category")
  void $
    QAuto.updateAutoApplyCohortMapping
      row{DAuto.vehicleCategory = vehicleCategory,
          DAuto.allowIfNoMapping = allowIfNoMapping,
          DAuto.enabled = enabled
         }
  let categoriesToClear =
        if row.vehicleCategory == vehicleCategory
          then [vehicleCategory]
          else [row.vehicleCategory, vehicleCategory]
  handle.clearAutoApplyCacheByMerchantAndCity row.merchantId row.merchantOperatingCityId categoriesToClear
  pure Success

getIncentiveJourneyAutoApplyCohortList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe DTV.VehicleCategory ->
  Maybe Bool ->
  m Common.AutoApplyCohortMappingListRes
getIncentiveJourneyAutoApplyCohortList handle merchantShortId opCity mbLimit mbOffset mbVehicleCategory mbEnabled = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  rows <-
    QAuto.findByMerchantAndCity
      (Just $ fromMaybe 20 mbLimit)
      (Just $ fromMaybe 0 mbOffset)
      (ID.cast merchant.id)
      (ID.cast merchantOpCityId)
      mbVehicleCategory
      mbEnabled
  cjms <- QCJMExtra.findByIds (map (.cohortJourneyMappingId) rows)
  cohorts <- QCDExtra.findByIds (map (.cohortId) cjms)
  journeys <- QJourney.findByIds (map (.journeyId) cjms)
  let cjmById = HM.fromList $ map (\cjm -> (cjm.id, cjm)) cjms
      cohortById = HM.fromList $ map (\cohort -> (cohort.id, cohort)) cohorts
      journeyById = HM.fromList $ map (\journey -> (journey.id, journey)) journeys
  pure
    Common.AutoApplyCohortMappingListRes
      { mappings =
          mapMaybe
            ( \row -> do
                cjm <- HM.lookup row.cohortJourneyMappingId cjmById
                cohort <- HM.lookup cjm.cohortId cohortById
                journey <- HM.lookup cjm.journeyId journeyById
                pure $
                  Common.AutoApplyCohortMappingListItem
                    { autoApplyCohortMappingId = ID.cast row.id,
                      cohortJourneyMappingId = ID.cast row.cohortJourneyMappingId,
                      cohortId = ID.cast cohort.id,
                      cohortName = cohort.name,
                      cohortCategory = cohort.category,
                      cohortRule = cohort.cohortRule,
                      journeyId = ID.cast journey.id,
                      journeyName = journey.name,
                      journeyType = toApiJourneyType journey.journeyType,
                      cohortMappingEnabled = cjm.enabled,
                      merchantId = row.merchantId.getId,
                      merchantOperatingCityId = row.merchantOperatingCityId.getId,
                      vehicleCategory = row.vehicleCategory,
                      allowIfNoMapping = row.allowIfNoMapping,
                      enabled = row.enabled,
                      createdAt = row.createdAt,
                      updatedAt = row.updatedAt
                    }
            )
            rows
      }

isValidSubscriptionServiceName :: Text -> Bool
isValidSubscriptionServiceName serviceName =
  serviceName `elem` ["YATRI_SUBSCRIPTION", "PREPAID_SUBSCRIPTION", "YATRI_RENTAL"]
    || T.isPrefixOf "DASHCAM_RENTAL_" serviceName
