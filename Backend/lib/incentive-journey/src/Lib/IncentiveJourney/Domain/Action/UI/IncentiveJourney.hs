module Lib.IncentiveJourney.Domain.Action.UI.IncentiveJourney
  ( getIncentiveJourneyList,
    getIncentiveJourneyHistory,
    postIncentiveJourneyOptIn,
  )
where

import qualified Data.HashMap.Strict as HM
import Data.List (find, nub, nubBy, sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Time (Day, UTCTime (UTCTime), addDays, defaultTimeLocale, parseTimeM, utctDay)
import EulerHS.Prelude hiding (find, id, sortOn)
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.Common as IJC
import qualified Lib.IncentiveJourney.Common.UI.IncentiveJourney as API
import Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle (ServiceHandle (..))
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as DIJC
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.RewardMetadata as RM
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMapping as QUCM
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra

buildSpecialLocationNames :: BeamFlow m r => ServiceHandle m -> [DIJM.IncentiveJourneyMilestone] -> m [(Text, Text)]
buildSpecialLocationNames handle milestones = do
  let locationIds =
        nub $
          concatMap
            (\milestone -> fromMaybe [] milestone.specialLocationIds)
            milestones
  case handle.findSpecialLocationNameById of
    Nothing -> pure [(lid, lid) | lid <- locationIds]
    Just findName -> do
      pairs <- forM locationIds $ \lid -> do
        mbName <- findName lid
        pure (lid, fromMaybe lid mbName)
      pure pairs

toSpecialLocationNames :: [(Text, Text)] -> Maybe [Text] -> Maybe [Text]
toSpecialLocationNames specialLocationNames =
  fmap (map resolveName)
  where
    resolveName locationId = maybe locationId snd (find ((== locationId) . fst) specialLocationNames)

resolveDisplayRewardValue :: DIJM.IncentiveJourneyMilestone -> Maybe Int
resolveDisplayRewardValue = (.rewardValue)

-- | Driver/rider self opt-in for OptIn cohorts. Requires invite UCM row.
postIncentiveJourneyOptIn ::
  BeamFlow m r =>
  ServiceHandle m ->
  ( Maybe (Id IJC.Person),
    Id IJC.Merchant,
    Id IJC.MerchantOperatingCity
  ) ->
  API.OptInIncentiveJourneyReq ->
  m APISuccess
postIncentiveJourneyOptIn handle (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person id passed")
  cjm <-
    QCJMExtra.findCohortJourneyMappingById req.cohortJourneyMappingId
      >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == merchantId && cjm.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  unless (fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.OptIn) $
    throwError (InvalidRequest "Opt-in is only supported for OptIn campaigns")
  unless cjm.enabled $
    throwError (InvalidRequest "Cohort journey mapping is disabled")
  journey <-
    handle.getOneJourney cjm.journeyId
      >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  let endDate = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
      -- Invite UCM.validTill may overshoot exclusive end (e.g. end-of-day after last streak
      -- day). Clamp so drivers can still opt in on the last active day; == endDate is OK.
      validTill = min req.validTill endDate
  when (localTime >= endDate) $
    throwError (InvalidRequest "Cohort journey mapping has expired")
  when (validTill <= localTime) $
    throwError (InvalidRequest "validTill must be in the future")
  when (Mg.cjmHasControlFeatures cjm) $ do
    assignments <- handle.findAssignmentsByUserId personId
    rows <- forM assignments $ \a -> do
      mbJourney <- handle.getOneJourney a.cohortJourneyMapping.journeyId
      let journeyType = maybe DIJ.Daily (.journeyType) mbJourney
      pure (a.cohortJourneyMapping, a.userCohortMapping, journeyType)
    whenJust (CampaignSync.findControlFeaturesSlotConflict localTime cjm.id.getId rows) $ \otherCjmId ->
      throwError $
        InvalidRequest $
          "Driver already has an active campaign with control features: " <> otherCjmId
  -- Driver self-opt-in only: reject unassigned / disabled invites (dashboard may re-enable).
  inviteUcm <-
    QUCM.findByUserIdAndCohortMappingId personId cjm.id
      >>= fromMaybeM (InvalidRequest "User cohort mapping invite not found; assign/invite first")
  unless inviteUcm.enabled $
    throwError (InvalidRequest "Invite is disabled; contact support or wait for a new invite")
  let optInPeriod = IJ.resolveCampaignOptInPeriod cjm req.optInPeriod
  ucm <- QUCMExtra.markUserCohortMappingOptedIn personId cjm.id optInPeriod validTill localTime "driver"
  handle.clearAssignmentCacheByPersonId personId
  -- Tag: min(campaign end, period end, stored UCM.validTill). Mark keeps max(existing, req).
  let tagValidTill =
        min endDate $
          min ucm.validTill $
            IJ.optInPeriodExclusiveEnd localTime optInPeriod (Just cjm.startDate)
  whenJust handle.syncCampaignMembership $ \sync -> do
    milestones <- sortOn (.order) <$> handle.getMilestonesByJourneyId journey.id
    case CampaignSync.mkHotPathSync localTime journey cjm milestones True (Just tagValidTill) of
      Nothing -> pure ()
      Just payload -> sync personId (Just payload)
  pure Success

mkUiOptInStatus :: UTCTime -> DCJM.CohortJourneyMapping -> Maybe DUCM.UserCohortMapping -> API.OptInStatus
mkUiOptInStatus localNow cjm mbUcm =
  case fromMaybe DCJM.Assigned cjm.campaignUserLinkType of
    DCJM.Assigned -> API.NotRequired
    DCJM.OptIn ->
      if maybe False (IJ.isOptInActiveForLocalTime localNow (Just cjm.startDate)) mbUcm
        then API.OptedIn
        else API.Pending

-- | Clear period-stale OptIn rows so list returns Pending and tags drop. True if anything cleared.
lazyClearStaleOptIns ::
  BeamFlow m r =>
  ServiceHandle m ->
  Id IJC.Person ->
  UTCTime ->
  [IJ.JourneyAssignment] ->
  m Bool
lazyClearStaleOptIns handle personId localTime assignments = do
  let stale =
        [ (cjm, optedInAt)
          | a <- assignments,
            let cjm = a.cohortJourneyMapping,
            fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.OptIn,
            Just ucm <- [a.userCohortMapping],
            IJ.hasStaleOptIn localTime (Just cjm.startDate) ucm,
            Just optedInAt <- [ucm.optedInAt]
        ]
  if null stale
    then pure False
    else do
      -- CAS on optedInAt so a concurrent POST opt-in is not wiped; only drop tag if clear won.
      forM_ stale $ \(cjm, staleOptedInAt) -> do
        didClear <- QUCMExtra.clearOptInUserCohortMappingIfOptedInAt personId cjm.id staleOptedInAt
        when didClear $
          whenJust handle.clearCampaignMembership $ \clear -> clear personId cjm.id
      handle.clearAssignmentCacheByPersonId personId
      -- Always re-fetch after attempting (even if all CAS lost) so list does not serve the stale snapshot.
      pure True

getIncentiveJourneyList ::
  BeamFlow m r =>
  ServiceHandle m ->
  ( Maybe (Id IJC.Person),
    Id IJC.Merchant,
    Id IJC.MerchantOperatingCity
  ) ->
  Maybe Int ->
  Maybe Int ->
  m API.IncentiveJourneyListRes
getIncentiveJourneyList handle (mbPersonId, merchantId, merchantOpCityId) mbLimit mbOffset = do
  driverId <- mbPersonId & fromMaybeM (PersonNotFound "No person id passed")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  -- Include pending OptIn invites so FE can surface the opt-in popup (cjmId / validTill).
  -- Eval / settle / tags keep using findAssignmentsByUserId (period-active OptIn).
  assignments0 <- handle.findDashboardAssignmentsByUserId driverId
  -- Capture after fetch so a same-request period-boundary opt-in stamp is not treated as stale.
  localTime <- getLocalCurrentTime timeDiffFromUtc
  cleared <- lazyClearStaleOptIns handle driverId localTime assignments0
  assignments <-
    if cleared
      then handle.findDashboardAssignmentsByUserId driverId
      else pure assignments0
  let mappedJourneyIds = map ((.journeyId) . (.cohortJourneyMapping)) assignments
  if null mappedJourneyIds
    then pure API.IncentiveJourneyListRes {journeys = []}
    else do
      allJourneys <- handle.getJourneysByIds mappedJourneyIds
      let matching = allJourneys
          journeysWithMapping =
            [ (j, cjm)
              | j <- matching,
                assignment <- assignments,
                let cjm = assignment.cohortJourneyMapping,
                cjm.journeyId == j.id,
                cjm.enabled,
                cjm.merchantId == merchantId,
                cjm.merchantOperatingCityId == merchantOpCityId,
                IJ.isJourneyWindowActiveFor localTime j cjm
            ]
          orderedPairs = IJ.orderJourneyAssignmentPairsForDisplay localTime journeysWithMapping
          pagedPairs =
            take (fromMaybe (length orderedPairs) mbLimit)
              . drop (fromMaybe 0 mbOffset)
              $ orderedPairs
      if null pagedPairs
        then pure API.IncentiveJourneyListRes {journeys = []}
        else do
          cjmAmounts <- maybe (pure []) ($ merchantOpCityId) handle.findCampaignCancellationAmounts
          journeys <-
            forM pagedPairs $ \(journey, cjm) -> do
              milestones <- handle.loadJourneyMilestones journey.id
              let periodKey = IJ.mkJourneyPeriodKeyFor localTime journey cjm.startDate
                  -- Inclusive last day for drivers (backend window uses exclusive computeStreakEndDate).
                  endDate =
                    IJ.displayStreakEndDate
                      cjm.startDate
                      cjm.streakRange
                      journey.journeyType
                  mbUcm =
                    listToMaybe
                      [ ucm
                        | a <- assignments,
                          a.cohortJourneyMapping.id == cjm.id,
                          Just ucm <- [a.userCohortMapping]
                      ]
                  linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
              statsRows <- handle.findStatsByPersonIdCjmAndPeriodKey driverId cjm.id periodKey
              specialLocationNames <- buildSpecialLocationNames handle milestones
              items <- mapM (toMilestoneItem specialLocationNames statsRows) milestones
              pure $
                API.IncentiveJourneyListItem
                  { campaignUserLinkType = linkType,
                    cohortJourneyMappingId = cjm.id,
                    journeyId = journey.id,
                    name = journey.name,
                    description = journey.description,
                    journeyType = journey.journeyType,
                    controlFeatures = cjm.controlFeatures,
                    periodDays = RM.streakMetaPeriodDays cjm.streakEndRewardMetadata,
                    startDate = cjm.startDate,
                    endDate = endDate,
                    streakRange = cjm.streakRange,
                    enabled = cjm.enabled,
                    optInStatus = mkUiOptInStatus localTime cjm mbUcm,
                    optedInAt = mbUcm >>= (.optedInAt),
                    optInPeriod = IJ.listOptInPeriod cjm,
                    validTill = (.validTill) <$> mbUcm,
                    streakEndRewardType = cjm.streakEndRewardType,
                    streakEndRewardValue = cjm.streakEndRewardValue,
                    streakEndRewardMetadata = mkUiRewardMetadata cjm.streakEndRewardMetadata,
                    streakEndSubscriptionWaiveOff = mkUiStreakEndSubscriptionWaiveOff cjm,
                    cancellationConsequenceAmount = snd <$> find ((== cjm.id) . fst) cjmAmounts,
                    milestones = items
                  }
          pure API.IncentiveJourneyListRes {journeys = journeys}

-- | Driver UI: typed NetOff/slab meta. Omit when empty so Coins/SWO-only rows stay light.
-- Also used for CJM streakEndRewardMetadata (extra streak-only keys are ignored by the parser).
mkUiRewardMetadata :: Maybe Value -> Maybe RM.MilestoneRewardMeta
mkUiRewardMetadata Nothing = Nothing
mkUiRewardMetadata mbMeta =
  let meta = RM.parseMilestoneRewardMeta mbMeta
   in if null meta.mgAmountSlabs
        && null meta.percentSlabs
        && null meta.violationPercentSlabs
        && null meta.violationMetrics
        && not meta.includeEarningsAllDay
        then Nothing
        else Just meta

-- | Streak-end SWO for list/history.
mkUiStreakEndSubscriptionWaiveOff :: DCJM.CohortJourneyMapping -> Maybe API.SubscriptionWaiveOffConfig
mkUiStreakEndSubscriptionWaiveOff cjm =
  case cjm.streakEndRewardType of
    Just DIJC.SubscriptionWaiveOff ->
      ( \spec ->
          API.SubscriptionWaiveOffConfig
            { percentage = spec.percentage,
              daysValidFor = spec.daysValidFor,
              serviceName = spec.serviceName,
              waiveOffMode = spec.waiveOffMode
            }
      )
        <$> IJ.mkSubscriptionWaiveOffSpec
          cjm.streakEndRewardValue
          cjm.streakEndRewardExpirationAt
          cjm.streakEndRewardMetadata
    _ -> Nothing

toMilestoneItem :: BeamFlow m r => [(Text, Text)] -> [DIJS.IncentiveJourneyStats] -> DIJM.IncentiveJourneyMilestone -> m API.IncentiveJourneyMilestoneItem
toMilestoneItem specialLocationNames statsRows milestone = do
  let mbStats = find (\s -> s.milestoneId == milestone.id) statsRows
      displayRewardValue = resolveDisplayRewardValue milestone
  pure $
    API.IncentiveJourneyMilestoneItem
      { milestoneId = milestone.id,
        name = milestone.name,
        description = milestone.description,
        order = milestone.order,
        conditionType = milestone.conditionType,
        conditionOperator = milestone.conditionOperator,
        conditionValue = milestone.conditionValue,
        evaluation = milestone.evaluation,
        rewardMetadata = mkUiRewardMetadata milestone.rewardMetadata,
        areaType = milestone.areaType,
        specialLocationNames = toSpecialLocationNames specialLocationNames milestone.specialLocationIds,
        vehicleCategory = milestone.vehicleCategory,
        serviceTierType = milestone.serviceTierType,
        rewardType = milestone.rewardType,
        rewardValue = displayRewardValue,
        rewardedAmount = mbStats >>= (.rewardedAmount),
        subscriptionWaiveOff =
          case milestone.rewardType of
            DIJC.SubscriptionWaiveOff ->
              ( \spec ->
                  API.SubscriptionWaiveOffConfig
                    { percentage = spec.percentage,
                      daysValidFor = spec.daysValidFor,
                      serviceName = spec.serviceName,
                      waiveOffMode = spec.waiveOffMode
                    }
              )
                <$> IJ.mkSubscriptionWaiveOffSpec
                  milestone.rewardValue
                  milestone.rewardExpirationAt
                  milestone.rewardMetadata
            _ -> Nothing,
        timeBounds = milestone.timeBounds,
        status = maybe DIJS.NotStarted (.status) mbStats,
        currentValue = maybe 0 (.currentValue) mbStats,
        currentMetrics = mbStats >>= (.currentMetrics)
      }

getIncentiveJourneyHistory ::
  BeamFlow m r =>
  ServiceHandle m ->
  ( Maybe (Id IJC.Person),
    Id IJC.Merchant,
    Id IJC.MerchantOperatingCity
  ) ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  m API.IncentiveJourneyHistoryRes
getIncentiveJourneyHistory handle (mbPersonId, merchantId, merchantOpCityId) mbDate mbLimit mbOffset = do
  driverId <- mbPersonId & fromMaybeM (PersonNotFound "No person id passed")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  let historyDay = fromMaybe (utctDay localTime) (mbDate >>= parseDateText)
      historyDayUtc = UTCTime historyDay 0
      dailyPeriodKey = IJ.mkDailyPeriodKey historyDayUtc
      limitVal = fromMaybe 30 mbLimit
      offsetVal = fromMaybe 0 mbOffset
  -- Memberships (Assigned + Pending/period-stale OptIn), not eval-gated assignments.
  -- History treats a campaign as a campaign: missed days synthesize NotStarted even if the
  -- driver never opted in that day (no stats). Eval/settle still use findAssignmentsByUserId.
  assignments <- handle.findDashboardAssignmentsByUserId driverId
  -- Include expired/disabled UCMs so Week:/Month: history keys stay findable after opt-out.
  allUcms <- QUCM.findByUserId driverId
  let assignmentJourneyIds = nub $ map ((.journeyId) . (.cohortJourneyMapping)) assignments
      assignmentCjmIds = map ((.id) . (.cohortJourneyMapping)) assignments
      inactiveUcmCjmIds =
        nub
          [ ucm.cohortMappingId
            | ucm <- allUcms,
              ucm.cohortMappingId `notElem` assignmentCjmIds
          ]
  assignmentJourneys <-
    if null assignmentJourneyIds
      then pure []
      else handle.getJourneysByIds assignmentJourneyIds
  inactiveCjms <- QCJMExtra.findByIds inactiveUcmCjmIds
  let inactiveCjmFiltered =
        [ cjm
          | cjm <- inactiveCjms,
            cjm.merchantId == merchantId,
            cjm.merchantOperatingCityId == merchantOpCityId
        ]
      inactiveJourneyIds = nub $ map (.journeyId) inactiveCjmFiltered
  inactiveJourneys <-
    if null inactiveJourneyIds
      then pure []
      else handle.getJourneysByIds inactiveJourneyIds
  let dayStart = historyDayUtc
      dayEnd = UTCTime (addDays 1 historyDay) 0
      -- Daily key + anchored Week:/Month: keys from active assignments and past UCMs.
      anchoredPeriodKeys =
        nub $
          [ IJ.mkJourneyPeriodKeyFor historyDayUtc journey cjm.startDate
            | assignment <- assignments,
              let cjm = assignment.cohortJourneyMapping,
              journey <- assignmentJourneys,
              journey.id == cjm.journeyId,
              cjm.enabled,
              cjm.merchantId == merchantId,
              cjm.merchantOperatingCityId == merchantOpCityId
          ]
            <> [ IJ.mkJourneyPeriodKeyFor historyDayUtc journey cjm.startDate
                 | cjm <- inactiveCjmFiltered,
                   journey <- inactiveJourneys,
                   journey.id == cjm.journeyId,
                   historyDayOverlapsJourney dayStart dayEnd journey cjm
               ]
      periodKeysToFetch = nub (dailyPeriodKey : anchoredPeriodKeys)
  statsRowsNested <- forM periodKeysToFetch $ handle.findStatsByPersonIdAndPeriodKey driverId
  let statsRows = nubBy (\a b -> a.id == b.id) (concat statsRowsNested)
      statsCampaigns = nub [(stats.journeyId, stats.cohortJourneyMappingId) | stats <- statsRows]
      statsCjmIds = mapMaybe snd statsCampaigns
      -- Reuse journeys already loaded for period keys; batch-fetch only missing stats ids.
      journeysById0 =
        HM.fromList [(j.id, j) | j <- assignmentJourneys <> inactiveJourneys]
      missingStatsJourneyIds =
        nub
          [ journeyId
            | (journeyId, _) <- statsCampaigns,
              not (HM.member journeyId journeysById0)
          ]
  missingStatsJourneys <-
    if null missingStatsJourneyIds
      then pure []
      else handle.getJourneysByIds missingStatsJourneyIds
  let journeysById =
        journeysById0 <> HM.fromList [(j.id, j) | j <- missingStatsJourneys]
  statsExpandedPairs <-
    forM
      statsCampaigns
      ( \(journeyId, mbCohortJourneyMappingId) -> do
          let mbJourney = HM.lookup journeyId journeysById
              journeyStats =
                filter
                  (\s -> s.journeyId == journeyId && s.cohortJourneyMappingId == mbCohortJourneyMappingId)
                  statsRows
          expandHistoryJourney handle historyDayUtc journeyId mbCohortJourneyMappingId mbJourney journeyStats assignments
      )
  let statsExpanded = concatMap fst statsExpandedPairs
      statsCampaignsMeta = mapMaybe snd statsExpandedPairs
  -- Eligible memberships with no stats for this date still belong in history (Assigned or OptIn).
  -- Another campaign of the same journey is included when its own rows are absent.
  -- The app shows those untouched milestones as missed. Status stays NotStarted.
  let candidateCjms =
        [ cjm
          | assignment <- assignments,
            let cjm = assignment.cohortJourneyMapping,
            cjm.enabled,
            cjm.merchantId == merchantId,
            cjm.merchantOperatingCityId == merchantOpCityId,
            cjm.id `notElem` statsCjmIds
        ]
      -- Candidates are assignment CJMs — journey templates are already in journeysById.
      eligiblePairs =
        [ (journey, cjm)
          | cjm <- candidateCjms,
            Just journey <- [HM.lookup cjm.journeyId journeysById],
            historyDayOverlapsJourney dayStart dayEnd journey cjm
        ]
  eligibleExpandedPairs <-
    forM eligiblePairs (\(journey, cjm) -> expandHistoryJourney handle historyDayUtc journey.id (Just cjm.id) (Just journey) [] assignments)
  let eligibleExpanded = concatMap fst eligibleExpandedPairs
      eligibleCampaignsMeta = mapMaybe snd eligibleExpandedPairs
      historyAll = statsExpanded <> eligibleExpanded
      history =
        take limitVal
          . drop offsetVal
          $ historyAll
      historyCjmIds =
        nub $
          mapMaybe (.cohortJourneyMappingId) history
      -- One streak-config entry per CJM in the paged history.
      campaigns =
        nubBy
          (\a b -> a.cohortJourneyMappingId == b.cohortJourneyMappingId)
          [ c
            | c <- statsCampaignsMeta <> eligibleCampaignsMeta,
              c.cohortJourneyMappingId `elem` historyCjmIds
          ]
  pure API.IncentiveJourneyHistoryRes {history = history, campaigns = campaigns}

-- | Milestone rows for the history date + optional once-per-CJM streak config sidecar.
expandHistoryJourney ::
  BeamFlow m r =>
  ServiceHandle m ->
  UTCTime ->
  Id DIJ.IncentiveJourney ->
  Maybe (Id DCJM.CohortJourneyMapping) ->
  Maybe DIJ.IncentiveJourney ->
  [DIJS.IncentiveJourneyStats] ->
  [IJ.JourneyAssignment] ->
  m ([API.IncentiveJourneyHistoryItem], Maybe API.IncentiveJourneyHistoryCampaign)
expandHistoryJourney handle historyDayUtc journeyId mbCohortJourneyMappingId mbJourney journeyStats assignments = do
  milestones <- handle.loadJourneyMilestones journeyId
  specialLocationNames <- buildSpecialLocationNames handle milestones
  -- Fall back to DB when the mapping is no longer in active assignments (expired UCM).
  mbCjm <-
    case mbCohortJourneyMappingId of
      Just cjmId ->
        case find (\a -> a.cohortJourneyMapping.id == cjmId) assignments of
          Just assignment -> pure (Just assignment.cohortJourneyMapping)
          Nothing -> QCJMExtra.findCohortJourneyMappingById cjmId
      Nothing -> pure Nothing
  let journeyName = maybe journeyId.getId (.name) mbJourney
      journeyDescription = mbJourney >>= (.description)
      journeyType = maybe DIJ.Daily (.journeyType) mbJourney
      controlFeatures = mbCjm >>= (.controlFeatures)
      periodDays = RM.streakMetaPeriodDays (mbCjm >>= (.streakEndRewardMetadata))
      mbStartDate = (.startDate) <$> mbCjm
      mbCampaign =
        case mbCjm of
          Just cjm ->
            Just $
              API.IncentiveJourneyHistoryCampaign
                { cohortJourneyMappingId = cjm.id,
                  journeyId = journeyId,
                  periodDays = periodDays,
                  streakEndRewardType = cjm.streakEndRewardType,
                  streakEndRewardValue = cjm.streakEndRewardValue,
                  streakEndRewardMetadata = mkUiRewardMetadata cjm.streakEndRewardMetadata,
                  streakEndSubscriptionWaiveOff = mkUiStreakEndSubscriptionWaiveOff cjm
                }
          Nothing -> Nothing
      defaultPeriodKey =
        case listToMaybe journeyStats of
          Just stats -> stats.periodKey
          Nothing ->
            case (mbJourney, mbStartDate) of
              (Just journey, Just startDate) -> IJ.mkJourneyPeriodKeyFor historyDayUtc journey startDate
              _ -> IJ.mkDailyPeriodKey historyDayUtc
  items <- forM milestones $ \milestone -> do
    let mbStats = find (\s -> s.milestoneId == milestone.id) journeyStats
        displayRewardValue = resolveDisplayRewardValue milestone
    pure $
      mkHistoryItem
        specialLocationNames
        journeyId
        mbCohortJourneyMappingId
        journeyName
        journeyDescription
        journeyType
        controlFeatures
        periodDays
        mbStartDate
        milestones
        milestone
        defaultPeriodKey
        displayRewardValue
        mbStats
  pure (items, mbCampaign)

-- | The history date overlaps the cohort mapping window. End is exclusive, same as the list check.
historyDayOverlapsJourney :: UTCTime -> UTCTime -> DIJ.IncentiveJourney -> DCJM.CohortJourneyMapping -> Bool
historyDayOverlapsJourney dayStart dayEnd journey cjm =
  let endDate = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
   in cjm.startDate < dayEnd && endDate > dayStart

mkHistoryItem ::
  [(Text, Text)] ->
  Id DIJ.IncentiveJourney ->
  Maybe (Id DCJM.CohortJourneyMapping) ->
  Text ->
  Maybe Text ->
  DIJ.IncentiveJourneyType ->
  Maybe Value ->
  Maybe Int ->
  Maybe UTCTime ->
  [DIJM.IncentiveJourneyMilestone] ->
  DIJM.IncentiveJourneyMilestone ->
  Text ->
  Maybe Int ->
  Maybe DIJS.IncentiveJourneyStats ->
  API.IncentiveJourneyHistoryItem
mkHistoryItem specialLocationNames journeyId mbCohortJourneyMappingId journeyName journeyDescription journeyType controlFeatures periodDays mbStartDate journeyMilestones milestone defaultPeriodKey displayRewardValue mbStats =
  let milestoneOrder = IJ.milestoneOrderInJourney milestone journeyMilestones
      periodEndExclusiveFor key =
        case mbStartDate of
          Just startDate -> IJ.periodExclusiveEndFromKeyForCampaign startDate key
          Nothing -> IJ.periodExclusiveEndFromKey key
   in case mbStats of
        Just stats ->
          API.IncentiveJourneyHistoryItem
            { journeyId = journeyId,
              cohortJourneyMappingId = mbCohortJourneyMappingId,
              journeyName = journeyName,
              journeyDescription = journeyDescription,
              journeyType = journeyType,
              controlFeatures = controlFeatures,
              periodDays = periodDays,
              currentMetrics = stats.currentMetrics,
              evaluation = milestone.evaluation,
              rewardMetadata = mkUiRewardMetadata milestone.rewardMetadata,
              milestoneId = milestone.id,
              milestoneName = milestone.name,
              milestoneDescription = milestone.description,
              milestoneOrder = milestoneOrder,
              conditionType = stats.conditionType,
              conditionOperator = stats.conditionOperator,
              conditionValue = stats.conditionValue,
              areaType = milestone.areaType,
              specialLocationNames = toSpecialLocationNames specialLocationNames milestone.specialLocationIds,
              currentValue = stats.currentValue,
              status = stats.status,
              rewardType = stats.rewardType,
              rewardValue = displayRewardValue,
              rewardedAmount = stats.rewardedAmount,
              periodKey = stats.periodKey,
              periodEndExclusive = periodEndExclusiveFor stats.periodKey,
              completedAt = completedAtForStatus stats.status stats.updatedAt,
              timeBounds = milestone.timeBounds
            }
        Nothing ->
          API.IncentiveJourneyHistoryItem
            { journeyId = journeyId,
              cohortJourneyMappingId = mbCohortJourneyMappingId,
              journeyName = journeyName,
              journeyDescription = journeyDescription,
              journeyType = journeyType,
              controlFeatures = controlFeatures,
              periodDays = periodDays,
              currentMetrics = Nothing,
              evaluation = milestone.evaluation,
              rewardMetadata = mkUiRewardMetadata milestone.rewardMetadata,
              milestoneId = milestone.id,
              milestoneName = milestone.name,
              milestoneDescription = milestone.description,
              milestoneOrder = milestoneOrder,
              conditionType = milestone.conditionType,
              conditionOperator = milestone.conditionOperator,
              conditionValue = milestone.conditionValue,
              areaType = milestone.areaType,
              specialLocationNames = toSpecialLocationNames specialLocationNames milestone.specialLocationIds,
              currentValue = 0,
              status = DIJS.NotStarted,
              rewardType = milestone.rewardType,
              rewardValue = displayRewardValue,
              rewardedAmount = Nothing,
              periodKey = defaultPeriodKey,
              periodEndExclusive = periodEndExclusiveFor defaultPeriodKey,
              completedAt = Nothing,
              timeBounds = milestone.timeBounds
            }

completedAtForStatus :: DIJS.JourneyMilestoneStatus -> UTCTime -> Maybe UTCTime
completedAtForStatus status updatedAt =
  case status of
    DIJS.Completed -> Just updatedAt
    DIJS.Rewarded -> Just updatedAt
    DIJS.WaivedOff -> Just updatedAt
    _ -> Nothing

parseDateText :: Text -> Maybe Day
parseDateText =
  parseTimeM True defaultTimeLocale "%Y-%m-%d" . T.unpack
