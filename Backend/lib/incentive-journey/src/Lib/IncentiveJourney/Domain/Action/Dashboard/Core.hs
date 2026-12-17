{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Shared dashboard logic for rider and provider.
-- Platform modules only adapt request fields (personId vs driverId) and response records.
module Lib.IncentiveJourney.Domain.Action.Dashboard.Core
  ( resolveMerchant,
    listJourneys,
    createJourney,
    listMilestones,
    updateMilestoneRewardMetadata,
    statsHistory,
    createCohort,
    listCohortJourneyRows,
    AssignmentView (..),
    AssignmentOptInStatus (..),
    listAssignmentViews,
    CampaignMembersFilter (..),
    CampaignMembersSummary (..),
    CampaignMemberView (..),
    listCampaignMembers,
    assignUser,
    unassignUser,
    optInUser,
    assertControlFeaturesSlotAvailable,
    assertNoExistingCohortJourneyMapping,
    rollCohortJourneyMapping,
  )
where

import Control.Monad.Extra (mapMaybeM)
import qualified Data.HashMap.Strict as HM
import Data.List (nub, sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..))
import EulerHS.Prelude hiding (id, sortOn)
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Error.BaseError.HTTPError
import qualified Kernel.Types.Id as ID
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.Common as IJC
import Lib.IncentiveJourney.Domain.Action.Dashboard.ServiceHandle (ServiceHandle (..))
import qualified Lib.IncentiveJourney.Domain.Types.AutoApplyCohortMapping as DAuto
import qualified Lib.IncentiveJourney.Domain.Types.CohortDetails as DCD
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as DIJC
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Queries.AutoApplyCohortMapping as QAuto
import qualified Lib.IncentiveJourney.Storage.Queries.AutoApplyCohortMappingExtra as QAutoExtra
import qualified Lib.IncentiveJourney.Storage.Queries.CohortDetailsExtra as QCDExtra
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourney as QJourney
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyMilestone as QMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyMilestoneExtra as QMilestoneExtra
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyStatsExtra as QStats
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMapping as QUCM
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra

resolveMerchant ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  m (IJC.MerchantInfo, ID.Id DIJC.MerchantOperatingCity)
resolveMerchant handle merchantShortId opCity = do
  merchant <- handle.findMerchantByShortId merchantShortId
  merchantOpCityId <- handle.getMerchantOpCityId merchant opCity
  pure (merchant, merchantOpCityId)

listJourneys ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (ID.Id DIJ.IncentiveJourney) ->
  Maybe DIJ.IncentiveJourneyType ->
  m [DIJ.IncentiveJourney]
listJourneys handle merchantShortId opCity mbLimit mbOffset mbJourneyId mbJourneyType = do
  void $ resolveMerchant handle merchantShortId opCity
  let limitVal = fromMaybe 20 mbLimit
      offsetVal = fromMaybe 0 mbOffset
  handle.getJourneys (Just limitVal) (Just offsetVal) mbJourneyId mbJourneyType

createJourney ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  DIJ.IncentiveJourneyType ->
  m (ID.Id DIJ.IncentiveJourney)
createJourney handle merchantShortId opCity name description journeyType = do
  void $ resolveMerchant handle merchantShortId opCity
  now <- getCurrentTime
  journeyId <- generateGUID
  let journey =
        DIJ.IncentiveJourney
          { id = journeyId,
            name = name,
            description = description,
            journeyType = journeyType,
            createdAt = now,
            updatedAt = now
          }
  QJourney.create journey
  handle.clearJourneyCache journey
  pure journeyId

listMilestones ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJ.IncentiveJourney ->
  Maybe Int ->
  Maybe Int ->
  m [DIJM.IncentiveJourneyMilestone]
listMilestones handle merchantShortId opCity journeyId mbLimit mbOffset = do
  void $ resolveMerchant handle merchantShortId opCity
  void $ QJourney.findById journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  milestones <- sortOn (.order) <$> handle.getMilestonesByJourneyId journeyId
  let limitVal = fromMaybe 20 mbLimit
      offsetVal = fromMaybe 0 mbOffset
  pure $ take limitVal . drop offsetVal $ milestones

-- | Live-campaign retune of rewardMetadata only.
-- Omitted/null keeps stored metadata. Platform-specific reward validation is injected
-- so Provider (Cash/SWO/NetOff) and Rider (Coins-only today) stay distinct.
updateMilestoneRewardMetadata ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJM.IncentiveJourneyMilestone ->
  Maybe Value ->
  (DIJM.IncentiveJourneyMilestone -> m ()) ->
  m ()
updateMilestoneRewardMetadata handle merchantShortId opCity milestoneId mbRewardMetadata validateReward = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  milestone <-
    QMilestone.findById milestoneId
      >>= fromMaybeM (InvalidRequest "Incentive journey milestone not found")
  unless
    ( milestone.merchantId == Just (ID.cast merchant.id)
        && milestone.merchantOperatingCityId == Just (ID.cast merchantOpCityId)
    )
    $ throwError (InvalidRequest "Milestone does not belong to this merchant/city")
  case mbRewardMetadata of
    Nothing -> pure ()
    Just meta -> do
      let updated = milestone {DIJM.rewardMetadata = Just meta}
      validateReward updated
      QMilestoneExtra.updateRewardMetadata milestoneId (Just meta)
      handle.clearMilestoneCacheByJourneyId milestone.journeyId

statsHistory ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJC.Person ->
  Maybe (ID.Id DIJ.IncentiveJourney) ->
  Maybe Int ->
  Maybe Int ->
  Day ->
  Day ->
  m [DIJS.IncentiveJourneyStats]
statsHistory handle merchantShortId opCity personId mbJourneyId mbLimit mbOffset fromDate toDate = do
  (_merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  when (toDate < fromDate) $ throwError (InvalidRequest "toDate must be >= fromDate")
  let (dayStart, _) = QStats.mkLocalDayUtcBounds fromDate timeDiffFromUtc
      (_, dayEndExclusive) = QStats.mkLocalDayUtcBounds toDate timeDiffFromUtc
  rows <- handle.findStatsHistoryByPersonId personId dayStart dayEndExclusive mbLimit mbOffset
  pure $ case mbJourneyId of
    Nothing -> rows
    Just journeyId -> filter (\stats -> stats.journeyId == journeyId) rows

createCohort ::
  BeamFlow m r =>
  Text ->
  Text ->
  Maybe Text ->
  Maybe Value ->
  m DCD.CohortDetails
createCohort name category description cohortRule = do
  when (T.null name) $ throwError (InvalidRequest "cohort name must be non-empty")
  when (T.null category) $ throwError (InvalidRequest "cohort category must be non-empty")
  mbExisting <- QCDExtra.findByNameAndCategory name category
  when (isJust mbExisting) $
    throwError (InvalidRequest "cohort with the same name and category already exists")
  QCDExtra.createCohortDetails name category description cohortRule

listCohortJourneyRows ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (ID.Id DCD.CohortDetails) ->
  Maybe Text ->
  Maybe Text ->
  Maybe DIJ.IncentiveJourneyType ->
  Maybe Bool ->
  m [(DCJM.CohortJourneyMapping, DCD.CohortDetails, DIJ.IncentiveJourney)]
listCohortJourneyRows handle merchantShortId opCity mbLimit mbOffset mbCohortId mbCohortName mbCohortCategory mbJourneyType mbIsActive = do
  (_merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  let limitVal = fromMaybe 20 mbLimit
      offsetVal = fromMaybe 0 mbOffset
  mbCohortIds <- resolveCohortIdFilter mbCohortId mbCohortName mbCohortCategory
  mbJourneyIds <- resolveJourneyIdFilter handle mbJourneyType
  mappings <-
    QCJMExtra.findByMerchantOperatingCityIdWithOptionalFilters
      (Just limitVal)
      (Just offsetVal)
      (ID.cast merchantOpCityId)
      mbCohortIds
      mbJourneyIds
      mbIsActive
  cohorts <- QCDExtra.findByIds (map (.cohortId) mappings)
  journeys <- QJourney.findByIds (map (.journeyId) mappings)
  let cohortById = HM.fromList $ map (\cohort -> (cohort.id, cohort)) cohorts
      journeyById = HM.fromList $ map (\journey -> (journey.id, journey)) journeys
  pure $
    mapMaybe
      ( \cjm -> do
          cohort <- HM.lookup cjm.cohortId cohortById
          journey <- HM.lookup cjm.journeyId journeyById
          pure (cjm, cohort, journey)
      )
      mappings

resolveCohortIdFilter ::
  BeamFlow m r =>
  Maybe (ID.Id DCD.CohortDetails) ->
  Maybe Text ->
  Maybe Text ->
  m (Maybe [ID.Id DCD.CohortDetails])
resolveCohortIdFilter mbCohortId mbCohortName mbCohortCategory =
  case mbCohortId of
    Just cohortId -> pure $ Just [cohortId]
    Nothing ->
      let mbName = case T.strip <$> mbCohortName of
            Just name | not (T.null name) -> Just name
            _ -> Nothing
          mbCategory = case T.strip <$> mbCohortCategory of
            Just cat | not (T.null cat) -> Just cat
            _ -> Nothing
       in case (mbName, mbCategory) of
            (Nothing, Nothing) -> pure Nothing
            _ -> do
              cohorts <- QCDExtra.findMatchingByOptionalNameAndCategory mbName mbCategory
              pure $ Just (map (.id) cohorts)

resolveJourneyIdFilter ::
  BeamFlow m r =>
  ServiceHandle m ->
  Maybe DIJ.IncentiveJourneyType ->
  m (Maybe [ID.Id DIJ.IncentiveJourney])
resolveJourneyIdFilter handle mbJourneyType =
  case mbJourneyType of
    Nothing -> pure Nothing
    Just journeyType -> do
      journeys <- handle.getJourneys Nothing Nothing Nothing (Just journeyType)
      pure $ Just (map (.id) journeys)

-- | Dashboard-facing opt-in membership. Distinct from CampaignUserLinkType so
-- Pending vs OptedIn is visible (userEnabled alone cannot tell them apart).
-- | NotRequired = Assigned campaign (no opt-in). Pending / OptedIn = OptIn invite state.
data AssignmentOptInStatus = NotRequired | Pending | OptedIn
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data AssignmentView = AssignmentView
  { cohortId :: ID.Id DCD.CohortDetails,
    cohortName :: Text,
    cohortCategory :: Text,
    cohortJourneyMappingId :: ID.Id DCJM.CohortJourneyMapping,
    journeyId :: ID.Id DIJ.IncentiveJourney,
    journeyName :: Text,
    journeyType :: DIJ.IncentiveJourneyType,
    controlFeatures :: Maybe Value,
    enabled :: Bool,
    userEnabled :: Bool,
    campaignUserLinkType :: DCJM.CampaignUserLinkType,
    optInStatus :: AssignmentOptInStatus,
    optedInAt :: Maybe UTCTime,
    startDate :: UTCTime,
    endDate :: UTCTime,
    streakRange :: Int,
    assignedAt :: UTCTime
  }

mkAssignmentOptInStatus :: UTCTime -> DCJM.CohortJourneyMapping -> Maybe DUCM.UserCohortMapping -> AssignmentOptInStatus
mkAssignmentOptInStatus localNow cjm mbUcm =
  case fromMaybe DCJM.Assigned cjm.campaignUserLinkType of
    DCJM.Assigned -> NotRequired
    DCJM.OptIn ->
      if maybe False (IJ.isOptInActiveForLocalTime localNow (Just cjm.startDate)) mbUcm
        then OptedIn
        else Pending

listAssignmentViews ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJC.Person ->
  m [AssignmentView]
listAssignmentViews handle merchantShortId opCity personId = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  -- Pending OptIn invites must appear here; eval / driver UI keep using
  -- findAssignmentsByUserId (opt-in filtered).
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  assignments <- handle.findDashboardAssignmentsByUserId personId
  items <- mapMaybeM (toAssignmentView localTime (ID.cast merchant.id) (ID.cast merchantOpCityId)) assignments
  pure $ sortOn (Down . (.assignedAt)) items

toAssignmentView ::
  BeamFlow m r =>
  UTCTime ->
  ID.Id DIJC.Merchant ->
  ID.Id DIJC.MerchantOperatingCity ->
  IJ.JourneyAssignment ->
  m (Maybe AssignmentView)
toAssignmentView localTime merchantId merchantOpCityId assignment = do
  let cjm = assignment.cohortJourneyMapping
  mbJourney <- QJourney.findById cjm.journeyId
  case mbJourney of
    Nothing -> pure Nothing
    Just journey
      | cjm.merchantId == merchantId
          && cjm.merchantOperatingCityId == merchantOpCityId -> do
        cohort <-
          QCDExtra.findCohortDetailsById cjm.cohortId
            >>= fromMaybeM (InvalidRequest "Cohort not found")
        let journeyType = journey.journeyType
            linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
            mbUcm = assignment.userCohortMapping
        pure $
          Just
            AssignmentView
              { cohortId = cohort.id,
                cohortName = cohort.name,
                cohortCategory = cohort.category,
                cohortJourneyMappingId = cjm.id,
                journeyId = journey.id,
                journeyName = journey.name,
                journeyType = journeyType,
                controlFeatures = cjm.controlFeatures,
                enabled = cjm.enabled,
                userEnabled = maybe True (.enabled) mbUcm,
                campaignUserLinkType = linkType,
                optInStatus = mkAssignmentOptInStatus localTime cjm mbUcm,
                optedInAt = mbUcm >>= (.optedInAt),
                startDate = cjm.startDate,
                endDate = IJ.displayStreakEndDate cjm.startDate cjm.streakRange journeyType,
                streakRange = cjm.streakRange,
                assignedAt = assignment.assignedAt
              }
    _ -> pure Nothing

-- | 404 for an unknown CJM id (members tab); older CJM endpoints keep InvalidRequest.
data IncentiveJourneyDashboardError
  = CohortJourneyMappingNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IncentiveJourneyDashboardError

instance IsBaseError IncentiveJourneyDashboardError where
  toMessage = \case
    CohortJourneyMappingNotFound cjmId -> Just $ "Cohort journey mapping not found: " <> cjmId

instance IsHTTPError IncentiveJourneyDashboardError where
  toErrorCode = \case
    CohortJourneyMappingNotFound _ -> "COHORT_JOURNEY_MAPPING_NOT_FOUND"
  toHttpCode = \case
    CohortJourneyMappingNotFound _ -> E404

instance IsAPIError IncentiveJourneyDashboardError

-- | optedInFrom (inclusive) / optedInTo (exclusive) are city-local, like the stored UCM.optedInAt.
data CampaignMembersFilter = CampaignMembersFilter
  { optInStatus :: Maybe AssignmentOptInStatus,
    optedInFrom :: Maybe UTCTime,
    optedInTo :: Maybe UTCTime,
    enabled :: Maybe Bool,
    activeNow :: Maybe Bool,
    userId :: Maybe (ID.Id DIJC.Person),
    limit :: Maybe Int,
    offset :: Maybe Int
  }

-- | Whole-campaign counts (filters and paging do not apply).
data CampaignMembersSummary = CampaignMembersSummary
  { total :: Int,
    optedIn :: Int,
    invited :: Int,
    disabled :: Int,
    expired :: Int,
    optedInToday :: Int,
    optInPeriod :: Maybe DCJM.OptInPeriod
  }

data CampaignMemberView = CampaignMemberView
  { userId :: ID.Id DIJC.Person,
    optInStatus :: AssignmentOptInStatus,
    -- | The cadence snapshot taken at opt-in, else the campaign's; Nothing for Assigned.
    optInPeriod :: Maybe DCJM.OptInPeriod,
    optedInAt :: Maybe UTCTime,
    optedInBy :: Maybe Text,
    assignedAt :: UTCTime,
    enabled :: Bool,
    validTill :: UTCTime,
    activeNow :: Bool
  }

-- | Whole-campaign summary + filtered page ordered by (createdAt, id). UCM / CJM times are city-local.
-- activeNow mirrors CampaignSync.assignmentOccupiesControlFeaturesSlot plus findActiveByUserId's liveness.
listCampaignMembers ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DCJM.CohortJourneyMapping ->
  CampaignMembersFilter ->
  m (CampaignMembersSummary, [CampaignMemberView])
listCampaignMembers handle merchantShortId opCity cjmId flt = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  cjm <- QCJMExtra.findCohortJourneyMappingById cjmId >>= fromMaybeM (CohortJourneyMappingNotFound cjmId.getId)
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  journey <- QJourney.findById cjm.journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localNow <- getLocalCurrentTime timeDiffFromUtc
  rows <- QUCM.findAllByCohortMappingId cjmId
  let todayStartLocal = UTCTime (utctDay localNow) 0
      campaignEnd = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
      campaignLive = cjm.enabled && localNow >= cjm.startDate && localNow < campaignEnd
      linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
      campaignOptInPeriod = IJ.listOptInPeriod cjm
      toView ucm =
        CampaignMemberView
          { userId = ucm.userId,
            optInStatus = mkAssignmentOptInStatus localNow cjm (Just ucm),
            optInPeriod = case linkType of
              DCJM.Assigned -> Nothing
              DCJM.OptIn -> ucm.optInPeriod <|> campaignOptInPeriod,
            optedInAt = ucm.optedInAt,
            optedInBy = ucm.optedInBy,
            assignedAt = ucm.createdAt,
            enabled = ucm.enabled,
            validTill = ucm.validTill,
            activeNow =
              campaignLive
                && ucm.enabled
                && ucm.validTill >= localNow
                && (linkType == DCJM.Assigned || IJ.isOptInActiveForLocalTime localNow (Just cjm.startDate) ucm)
          }
      views = map toView $ sortOn (\ucm -> (ucm.createdAt, ucm.id.getId)) rows
      -- One pass over the members; fromEnum turns each condition into a 0/1 increment.
      tally CampaignMembersSummary {..} v =
        CampaignMembersSummary
          { total = total + 1,
            optedIn = optedIn + fromEnum (v.enabled && v.optInStatus == OptedIn),
            invited = invited + fromEnum (v.enabled && v.optInStatus == Pending),
            disabled = disabled + fromEnum (not v.enabled),
            expired = expired + fromEnum (v.enabled && v.validTill < localNow),
            optedInToday = optedInToday + fromEnum (maybe False (>= todayStartLocal) v.optedInAt),
            optInPeriod
          }
      summary = foldl' tally (CampaignMembersSummary 0 0 0 0 0 0 campaignOptInPeriod) views
      matches v =
        maybe True (== v.optInStatus) flt.optInStatus
          && maybe True (\from -> maybe False (>= from) v.optedInAt) flt.optedInFrom
          && maybe True (\to -> maybe False (< to) v.optedInAt) flt.optedInTo
          && maybe True (== v.enabled) flt.enabled
          && maybe True (== v.activeNow) flt.activeNow
          && maybe True (== v.userId) flt.userId
      limitVal = max 1 . min 500 $ fromMaybe 50 flt.limit
      offsetVal = max 0 $ fromMaybe 0 flt.offset
      page = take limitVal . drop offsetVal $ filter matches views
  pure (summary, page)

assignUser ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJC.Person ->
  ID.Id DCJM.CohortJourneyMapping ->
  Bool ->
  UTCTime ->
  Text ->
  Text ->
  m ()
assignUser handle merchantShortId opCity personId cjmId enabled validTill notFoundMessage cityMessage = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  person <- handle.findPersonById personId >>= fromMaybeM (InvalidRequest notFoundMessage)
  unless (person.merchantId == merchant.id && person.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest cityMessage)
  cjm <- QCJMExtra.findCohortJourneyMappingById cjmId >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  journey <- QJourney.findById cjm.journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  let endDate = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
      linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
      -- OptIn: clamp to exclusive streak end (same as optInUser). Assigned keeps long validTill.
      cappedValidTill = if linkType == DCJM.OptIn then min validTill endDate else validTill
  when (localTime >= endDate) $
    throwError (InvalidRequest "Cohort journey mapping has expired")
  -- A disabled write never becomes an occupant, so it is not blocked by another campaign. An enabled
  -- write is always checked, even when validTill is already past: the dashboard still applies the
  -- campaign's area preference for it, which must not replace a live campaign's selection.
  when enabled $
    assertControlFeaturesSlotAvailable handle True personId cjm
  ucm <- QUCMExtra.upsertUserCohortMapping personId cjmId enabled cappedValidTill
  handle.clearAssignmentCacheByPersonId personId
  -- Disabled UCM: clear tag. Unassign also clears optedInAt — re-invite starts Pending.
  -- Re-enable with enabled=True: OptIn tag only when period-active; Assigned still syncs via mkHotPathSync.
  if not ucm.enabled
    then whenJust handle.clearCampaignMembership $ \clear -> clear personId cjmId
    else do
      -- Cap tag expiry at campaign end so a stale UCM.validTill cannot extend perks.
      let snapshotOptedIn = IJ.isOptInActiveForLocalTime localTime (Just cjm.startDate) ucm
          snapshotValidTill =
            if snapshotOptedIn
              then -- Missing optInPeriod → Daily (same default as isOptInActiveForLocalTime).

                let periodEnd =
                      IJ.optInPeriodExclusiveEnd
                        localTime
                        (fromMaybe DCJM.Daily ucm.optInPeriod)
                        (Just cjm.startDate)
                 in Just (min endDate (min ucm.validTill periodEnd))
              else Nothing
      syncMgMembershipSnapshot handle personId journey cjm snapshotOptedIn snapshotValidTill localTime

-- | Opt-in for OptIn cohorts. Requires an existing invite UCM row.
-- Cadence comes from CJM.optInPeriod (request optional fallback; default Daily).
optInUser ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJC.Person ->
  ID.Id DCJM.CohortJourneyMapping ->
  Maybe DCJM.OptInPeriod ->
  UTCTime ->
  Text ->
  Text ->
  Text ->
  m ()
optInUser handle merchantShortId opCity personId cjmId mbReqOptInPeriod validTill optedInBy notFoundMessage cityMessage = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  person <- handle.findPersonById personId >>= fromMaybeM (InvalidRequest notFoundMessage)
  unless (person.merchantId == merchant.id && person.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest cityMessage)
  cjm <- QCJMExtra.findCohortJourneyMappingById cjmId >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (cjm.merchantId == ID.cast merchant.id && cjm.merchantOperatingCityId == ID.cast merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  unless (fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.OptIn) $
    throwError (InvalidRequest "Opt-in is only supported for OptIn campaigns")
  unless cjm.enabled $
    throwError (InvalidRequest "Cohort journey mapping is disabled")
  journey <- QJourney.findById cjm.journeyId >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  timeDiffFromUtc <- handle.getTimeDiffFromUtc merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  let endDate = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
      optInPeriod = IJ.resolveCampaignOptInPeriod cjm mbReqOptInPeriod
      -- Same as driver UI: clamp overshooting invite/request validTill to exclusive end.
      cappedValidTill = min validTill endDate
  when (localTime >= endDate) $
    throwError (InvalidRequest "Cohort journey mapping has expired")
  when (cappedValidTill <= localTime) $
    throwError (InvalidRequest "validTill must be in the future")
  assertControlFeaturesSlotAvailable handle False personId cjm
  ucm <- QUCMExtra.markUserCohortMappingOptedIn personId cjmId optInPeriod cappedValidTill localTime optedInBy
  handle.clearAssignmentCacheByPersonId personId
  -- Tag: min(campaign end, period end, stored UCM.validTill). Mark keeps max(existing, req).
  let tagValidTill =
        min endDate $
          min ucm.validTill $
            IJ.optInPeriodExclusiveEnd localTime optInPeriod (Just cjm.startDate)
  syncMgMembershipSnapshot handle personId journey cjm True (Just tagValidTill) localTime

unassignUser ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.ShortId DIJC.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ID.Id DIJC.Person ->
  ID.Id DCJM.CohortJourneyMapping ->
  Text ->
  Text ->
  m ()
unassignUser handle merchantShortId opCity personId cjmId notFoundMessage cityMessage = do
  (merchant, merchantOpCityId) <- resolveMerchant handle merchantShortId opCity
  person <- handle.findPersonById personId >>= fromMaybeM (InvalidRequest notFoundMessage)
  unless (person.merchantId == merchant.id && person.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest cityMessage)
  QUCMExtra.disableUserCohortMapping personId cjmId
  handle.clearAssignmentCacheByPersonId personId
  whenJust handle.clearCampaignMembership $ \clear -> clear personId cjmId

-- | Reject a second controlFeatures campaign, or a second NetOff earnings campaign
-- (Assigned or OptIn, opted in or not). Not-started and ended campaigns, disabled
-- campaigns and disabled / expired UCMs are ignored.
--
-- 'includePendingInvites': True on assign (an enabled OptIn invite holds the slot even before
-- opt-in, read through the membership listing); False on opt-in, which keeps the same
-- assignment read as before (OptIn rows only once opted in).
assertControlFeaturesSlotAvailable ::
  BeamFlow m r =>
  ServiceHandle m ->
  Bool ->
  ID.Id DIJC.Person ->
  DCJM.CohortJourneyMapping ->
  m ()
assertControlFeaturesSlotAvailable handle includePendingInvites personId cjm = do
  newIsNetOff <- CampaignSync.isNetOffCampaign cjm <$> handle.getMilestonesByJourneyId cjm.journeyId
  when (Mg.cjmHasControlFeatures cjm || newIsNetOff) $ do
    timeDiffFromUtc <- handle.getTimeDiffFromUtc (ID.cast cjm.merchantOperatingCityId)
    localTime <- getLocalCurrentTime timeDiffFromUtc
    assignments <-
      if includePendingInvites
        then handle.findDashboardAssignmentsByUserId personId
        else handle.findAssignmentsByUserId personId
    -- Only assignments that can conflict need their journey / milestones read.
    let canConflict a =
          a.cohortJourneyMapping.id /= cjm.id
            && ( newIsNetOff
                   || (Mg.cjmHasControlFeatures cjm && Mg.cjmHasControlFeatures a.cohortJourneyMapping)
               )
    occupants <- forM (filter canConflict assignments) $ \a -> do
      mbJourney <- handle.getOneJourney a.cohortJourneyMapping.journeyId
      occupantNetOff <-
        if newIsNetOff
          then CampaignSync.isNetOffCampaign a.cohortJourneyMapping <$> handle.getMilestonesByJourneyId a.cohortJourneyMapping.journeyId
          else pure False
      pure
        CampaignSync.SlotOccupant
          { cohortJourneyMapping = a.cohortJourneyMapping,
            userCohortMapping = a.userCohortMapping,
            journeyType = maybe DIJ.Daily (.journeyType) mbJourney,
            netOff = occupantNetOff
          }
    whenJust (CampaignSync.findMgSlotConflict localTime cjm newIsNetOff occupants) $ \conflict ->
      throwError $ InvalidRequest $ CampaignSync.slotConflictMessage conflict

-- | Write / clear IJCampaign person tag (and AA reconcile via driver-app callback).
-- OptIn: tag only after optedIn. Assigned: never on assign/bulk — list fork ensures tags.
syncMgMembershipSnapshot ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.Id DIJC.Person ->
  DIJ.IncentiveJourney ->
  DCJM.CohortJourneyMapping ->
  Bool ->
  Maybe UTCTime ->
  UTCTime -> -- city-local now (window / tag gates)
  m ()
syncMgMembershipSnapshot handle personId journey cjm optedIn mbValidTill localTime =
  whenJust handle.syncCampaignMembership $ \sync -> do
    milestones <- sortOn (.order) <$> handle.getMilestonesByJourneyId journey.id
    case CampaignSync.mkHotPathSync localTime journey cjm milestones optedIn mbValidTill of
      Nothing ->
        -- Clear this CJM from the tag when invite-only OptIn or journey no longer needs tracking.
        when (fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.OptIn && not optedIn) $
          whenJust handle.clearCampaignMembership $ \clear -> clear personId cjm.id
      Just payload
        | CampaignSync.shouldDeferAssignedTag cjm ->
          pure ()
        | otherwise -> sync personId (Just payload)

-- | First create only. Later windows for the same city/cohort/journey must use roll.
assertNoExistingCohortJourneyMapping ::
  BeamFlow m r =>
  ID.Id DIJC.MerchantOperatingCity ->
  ID.Id DCD.CohortDetails ->
  ID.Id DIJ.IncentiveJourney ->
  m ()
assertNoExistingCohortJourneyMapping merchantOpCityId cohortId journeyId = do
  existing <-
    QCJMExtra.findAllByMerchantOperatingCityIdAndCohortIdAndJourneyId
      merchantOpCityId
      cohortId
      journeyId
  unless (null existing) $
    throwError
      ( InvalidRequest
          "Cohort journey mapping already exists for this city/cohort/journey; use /cohortJourney/roll to start the next campaign window"
      )

-- | Insert a new CJM row for the next window (same cohort/journey/streak/rewards).
-- Requires previousId to be the latest city/cohort/journey mapping (by startDate) so
-- auto-apply clone copies the live tip’s enabled rows — rolling an ancestor would copy
-- disabled rows and leave the new window never auto-applying. Also requires
-- newStartDate >= previous exclusive endDate and no overlap with any sibling window.
-- Clones auto-apply onto the new mapping and disables the previous auto-apply rows.
rollCohortJourneyMapping ::
  BeamFlow m r =>
  ServiceHandle m ->
  ID.Id DIJC.Merchant ->
  ID.Id DIJC.MerchantOperatingCity ->
  ID.Id DCJM.CohortJourneyMapping ->
  UTCTime ->
  m DCJM.CohortJourneyMapping
rollCohortJourneyMapping handle merchantId merchantOpCityId previousId newStartDate = do
  previous <-
    QCJMExtra.findCohortJourneyMappingById previousId
      >>= fromMaybeM (InvalidRequest "Cohort journey mapping not found")
  unless (previous.merchantId == merchantId && previous.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest "Cohort journey mapping does not belong to this merchant/city")
  journey <-
    QJourney.findById previous.journeyId
      >>= fromMaybeM (InvalidRequest "Incentive journey not found")
  let previousEnd = IJ.computeStreakEndDate previous.startDate previous.streakRange journey.journeyType
      newEnd = IJ.computeStreakEndDate newStartDate previous.streakRange journey.journeyType
  when (newStartDate < previousEnd) $
    throwError $
      InvalidRequest $
        "Roll startDate must be >= previous exclusive endDate ("
          <> show previousEnd
          <> ")"
  mbExact <-
    QCJMExtra.findByMerchantOperatingCityIdAndCohortIdAndJourneyIdAndStartDate
      previous.merchantOperatingCityId
      previous.cohortId
      previous.journeyId
      newStartDate
  whenJust mbExact $ \_ ->
    throwError (InvalidRequest "A cohort journey mapping already exists for this city/cohort/journey/startDate")
  siblings <-
    QCJMExtra.findAllByMerchantOperatingCityIdAndCohortIdAndJourneyId
      previous.merchantOperatingCityId
      previous.cohortId
      previous.journeyId
  -- Tip-only: A→B disables A's auto-apply; a later A→C would clone enabled=False onto C.
  case listToMaybe (sortOn (Down . (.startDate)) siblings) of
    Just latest
      | latest.id /= previous.id ->
        throwError $
          InvalidRequest $
            "Roll previous must be the latest cohort journey mapping for this city/cohort/journey (latest id "
              <> latest.id.getId
              <> ", startDate "
              <> show latest.startDate
              <> ")"
    _ -> pure ()
  -- Reject a second roll onto a different startDate that still overlaps an existing successor.
  let overlapping =
        [ cjm
          | cjm <- siblings,
            let otherEnd = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType,
            -- Half-open windows [start, end): overlap iff startA < endB && startB < endA.
            cjm.startDate < newEnd && newStartDate < otherEnd
        ]
  case overlapping of
    [] -> pure ()
    (conflict : _) ->
      throwError $
        InvalidRequest $
          "Roll window overlaps an existing cohort journey mapping for this city/cohort/journey (conflicting startDate "
            <> show conflict.startDate
            <> ")"
  rolled <-
    QCJMExtra.createCohortJourneyMapping
      previous.merchantId
      previous.merchantOperatingCityId
      previous.cohortId
      previous.journeyId
      newStartDate
      previous.streakRange
      previous.enabled
      (Just previous.id)
      previous.maxWaiveOffCount
      previous.streakEndRewardType
      previous.streakEndRewardValue
      previous.streakEndRewardExpirationAt
      previous.streakEndRewardMetadata
      previous.campaignUserLinkType
      previous.optInPeriod
      previous.controlFeatures
  rolloverAutoApplyMappings handle previous rolled
  handle.clearAssignmentCacheByCohortMappingId previous.id
  handle.clearAssignmentCacheByCohortMappingId rolled.id
  pure rolled

rolloverAutoApplyMappings ::
  BeamFlow m r =>
  ServiceHandle m ->
  DCJM.CohortJourneyMapping ->
  DCJM.CohortJourneyMapping ->
  m ()
rolloverAutoApplyMappings handle previous rolled = do
  oldRows <- QAuto.findByCohortJourneyMappingId previous.id
  forM_ oldRows $ \row -> do
    void $
      QAutoExtra.createAutoApplyCohortMapping
        rolled.id
        row.merchantId
        row.merchantOperatingCityId
        row.vehicleCategory
        row.allowIfNoMapping
        row.enabled
    void $ QAutoExtra.updateAutoApplyCohortMapping row {DAuto.enabled = False}
  let categoriesToClear = nub $ map (.vehicleCategory) oldRows
  unless (null oldRows) $
    handle.clearAutoApplyCacheByMerchantAndCity previous.merchantId previous.merchantOperatingCityId categoriesToClear
