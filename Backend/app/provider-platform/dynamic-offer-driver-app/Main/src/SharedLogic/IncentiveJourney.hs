{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

module SharedLogic.IncentiveJourney
  ( hasAssignedJourneys,
    findAssignmentsByUserId,
    cohortJourneyMappingIdsFromTags,
    findDashboardAssignmentsByUserId,
    selectPreferredJourney,
    orderJourneysForDisplay,
    mkJourneyPeriodKey,
    mkDailyPeriodKey,
    journeyTypeOrDefault,
    isJourneyWindowActive,
    evaluateDriverJourney,
    evaluateDriverBehaviorTick,
    syncDriverBehaviorMetricTick,
    forkSettleClosedPeriodsForList,
    forkEnsureAssignedCampaignTags,
    publishBehaviorMetricTick,
    bumpCampaignBehaviorMetric,
    bumpCampaignBehaviorMetricFromMemberships,
    bumpCampaignSilentAssignMetrics,
    recordQuoteResponseAndCampaignMetrics,
    loadJourneyMilestones,
    waiveDriverMilestone,
    inspectOrTriggerStreakEndReward,
    retryVerifiedVpaJourneyCashPayouts,
    clearDriverCampaignMembership,
    unassignDriverCohortMembership,
    syncTodayPingOnlineMinutesToCampaign,
    syncTodayLtsOnlineMinutesToCampaign,
    foldClosedLtsDaysIntoWeekMonthPeriods,
    JourneyCashPayoutFlow,
    JourneyRewardDispatchFlow,
  )
where

import Control.Applicative ((<|>))
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), addDays)
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPlan as DDriverPlan
import qualified Domain.Types.Extra.MerchantServiceConfig as DEMSC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Overlay as DOverlay
import qualified Domain.Types.PayoutConfig as Fields
import qualified Domain.Types.Person as DP
import Domain.Types.Plan (Plan (..), PlanBaseAmount (..))
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (TranslationKey (IncentiveJourney_RewardType))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DTV
import qualified Environment
import qualified Kernel.External.Payout.Interface as IPayout
import Kernel.External.Types (Language (..), SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Storage.Hedis (HedisLTSFlowEnv)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Storage.Hedis.Config (HedisFlow)
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorTracker.CampaignCancel as BTCancel
import qualified Lib.BehaviorTracker.CampaignOnline as BTOnline
import qualified Lib.BehaviorTracker.CampaignQuote as BTQuote
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverCoins.Coins as Coins
import qualified Lib.DriverCoins.IncentiveMetrics as IncentiveMetrics
import Lib.Finance (ResolvedAccountConfig (..), getEntriesByReference)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (CounterpartyType (DRIVER))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.BehaviorMetric as BM
import qualified Lib.IncentiveJourney.BehaviorMetricRedis as BMRedis
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.CampaignTag as CampaignTag
import Lib.IncentiveJourney.Condition (evaluateCondition)
import qualified Lib.IncentiveJourney.Convert as Convert
import qualified Lib.IncentiveJourney.Domain.Action.StatsSync as StatsSync
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as IJCommon
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS
import Lib.IncentiveJourney.Domain.Types.UserCohortMapping (UserCohortMapping (..))
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Period as Period
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.IncentiveJourney.Storage.CachedQueries.Assignment as CQAssignment
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourney as CQJourney
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourneyMilestone as CQMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyMilestone as QMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.IncentiveJourneyStatsExtra as QStatsExtra
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Yudhishthira.Tools.Utils as YUtils
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverOnlineHours as DriverOnlineHours
import qualified SharedLogic.DriverOnlineTime as DriverOnlineTime
import qualified SharedLogic.DriverPool as DriverPool
import qualified SharedLogic.Finance.PostActions as FinancePostActions
import qualified SharedLogic.Finance.Wallet as SLFW
import qualified SharedLogic.FleetDriverSettings as FDS
import qualified SharedLogic.IncentiveJourney.BehaviorTickPublisher as BehaviorTickPublisher
import qualified SharedLogic.IncentiveJourney.CampaignBehaviorBump as CampaignBehaviorBump
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..), getCampaignControls, mkBehaviorPeriodKey)
import qualified SharedLogic.IncentiveJourney.MetricBag as MetricBag
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaignSync
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.Overlay as CMP
import qualified Storage.CachedQueries.PlanExtra as CQP
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverPlan as SQPlan
import qualified Storage.Queries.DriverStatsExtra as QDriverStatsExtra
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVeh
import Tools.Encryption (decrypt)
import Tools.Error
import Tools.Notifications (mkOverlayReq, sendOverlay)
import qualified Tools.Payout as Payout

-- | Cash / wallet reward payout. Narrower than full journey evaluation so a verified-VPA
-- hook can call it; includes finance constraints for preferred wallet credit.
type JourneyCashPayoutFlow m r =
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    HedisLTSFlowEnv r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    Finance.HasActorInfo m r,
    BeamFlow m r,
    FinancePostActions.PostActionsEnv r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  )

type JourneyRewardDispatchFlow m r =
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    HedisLTSFlowEnv r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    PaymentBeamFlow.BeamFlow m r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    FinancePostActions.PostActionsEnv r, -- Cash/NetOff may credit wallet via createWalletEntryDelta
    Coins.EventFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    -- Closed-period settle ping cap + banking clamp (atlas_kafka driver_eda).
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m
  )

hasAssignedJourneys :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m Bool
hasAssignedJourneys personId = not . null <$> findAssignmentsByUserId personId

-- | City-local now for UCM.validTill (stored as local wall-clock UTCTime).
localNowForPersonCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m UTCTime
localNowForPersonCity merchantOpCityId = do
  transporterConfig <-
    getOneConfig
      (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
      Nothing
  case transporterConfig of
    Just tc -> getLocalCurrentTime tc.timeDiffFromUtc
    Nothing -> getCurrentTime

findAssignmentsByUserId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m [IJ.JourneyAssignment]
findAssignmentsByUserId personId = do
  mbPerson <- QPerson.findById personId
  mbVehicle <- QVeh.findById personId
  case mbPerson of
    Nothing -> do
      now <- getCurrentTime
      CQAssignment.findAssignmentsByUserId IJ.DriverActor (cast personId) now
    Just person -> do
      localNow <- localNowForPersonCity person.merchantOperatingCityId
      CQAssignment.findAssignmentsForDriver
        IJ.DriverActor
        (cast personId)
        (cast person.merchantId)
        (cast person.merchantOperatingCityId)
        (T.pack . show <$> (mbVehicle >>= (.category)))
        localNow

-- | The CohortJourneyMapping ids a driver is enrolled in, read from the driver's campaign
-- membership tags (Person.driverTag) — the same source the campaign dxCancel/dafCancel
-- behaviour bump uses. Zero assignment query; expired tags are filtered out. NOTE this is
-- the lazily-reconciled tag view (written by forkEnsureAssignedCampaignTags), so a freshly
-- enrolled / auto-apply cohort only shows up after the driver's next tag refresh.
-- | Cohort ids a driver is enrolled in, read from their IJCampaign person tags. Pure over
-- the tags the caller already holds (driverTag on the loaded Person) — no Person read here.
-- 'now' drops expired tags before extracting cjm ids.
cohortJourneyMappingIdsFromTags :: Maybe [LYT.TagNameValueExpiry] -> UTCTime -> [Id DCJM.CohortJourneyMapping]
cohortJourneyMappingIdsFromTags mbTags now =
  let tags = YUtils.filterExpiredTags' now (fromMaybe [] mbTags)
   in map (\m -> Id m.cjmId) (CampaignBehaviorBump.membershipsFromPersonTags tags)

-- | Dashboard list: pending OptIn invites included (no optedInAt filter).
findDashboardAssignmentsByUserId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m [IJ.JourneyAssignment]
findDashboardAssignmentsByUserId personId = do
  mbPerson <- QPerson.findById personId
  mbVehicle <- QVeh.findById personId
  case mbPerson of
    Nothing -> do
      now <- getCurrentTime
      CQAssignment.findMembershipsByUserId IJ.DriverActor (cast personId) now
    Just person -> do
      localNow <- localNowForPersonCity person.merchantOperatingCityId
      CQAssignment.findMembershipsForDriver
        IJ.DriverActor
        (cast personId)
        (cast person.merchantId)
        (cast person.merchantOperatingCityId)
        (T.pack . show <$> (mbVehicle >>= (.category)))
        localNow

journeyTypeOrDefault :: Maybe DIJ.IncentiveJourneyType -> DIJ.IncentiveJourneyType
journeyTypeOrDefault = IJ.journeyTypeOrDefault

selectPreferredJourney :: UTCTime -> [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)] -> Maybe DIJ.IncentiveJourney
selectPreferredJourney = IJ.selectPreferredJourney

orderJourneysForDisplay :: UTCTime -> [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)] -> [DIJ.IncentiveJourney]
orderJourneysForDisplay = IJ.orderJourneysForDisplay

isJourneyWindowActive :: UTCTime -> DIJ.IncentiveJourney -> DCJM.CohortJourneyMapping -> Bool
isJourneyWindowActive = IJ.isJourneyWindowActiveFor

mkJourneyPeriodKey :: UTCTime -> DIJ.IncentiveJourney -> UTCTime -> Text
mkJourneyPeriodKey = IJ.mkJourneyPeriodKeyFor

mkDailyPeriodKey :: UTCTime -> Text
mkDailyPeriodKey = IJ.mkDailyPeriodKey

loadJourneyMilestones ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DIJ.IncentiveJourney ->
  m [DIJM.IncentiveJourneyMilestone]
loadJourneyMilestones = CQMilestone.findByJourneyId IJ.DriverActor

sendMilestoneCompletedOverlay ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, HedisLTSFlowEnv r) =>
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  DIJ.IncentiveJourney ->
  DIJM.IncentiveJourneyMilestone ->
  [DIJM.IncentiveJourneyMilestone] ->
  Int ->
  m ()
sendMilestoneCompletedOverlay merchantOpCityId driverId journey milestone _journeyMilestones awarded = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let language = fromMaybe ENGLISH driver.language
  mOverlay <-
    CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory
      merchantOpCityId
      IJ.milestoneCompletedOverlayKey
      language
      Nothing
      Nothing
      Nothing
  whenJust mOverlay $ \overlay -> do
    rewardTypeLabel <-
      fromMaybe (IJ.englishDefaultRewardTypeLabel milestone.rewardType) . storedText
        <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (IncentiveJourney_RewardType milestone.rewardType)
    let displayReward = IJ.displayMilestoneRewardAmount awarded milestone
        applyTemplates = IJ.applyMilestoneOverlayTemplates journey milestone displayReward rewardTypeLabel
        -- Keep DB actions / link (e.g. OPEN_LINK → incentive history). Do not overwrite with the overlay key.
        overlay' =
          overlay
            { DOverlay.title = fmap applyTemplates overlay.title,
              DOverlay.description = fmap applyTemplates overlay.description,
              DOverlay.okButtonText = fmap applyTemplates overlay.okButtonText,
              DOverlay.cancelButtonText = fmap applyTemplates overlay.cancelButtonText,
              DOverlay.toastMessage = fmap applyTemplates overlay.toastMessage
            }
    sendOverlay merchantOpCityId driver $ mkOverlayReq overlay'

sendMilestoneWaivedOverlay ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, HedisLTSFlowEnv r) =>
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  DIJ.IncentiveJourney ->
  DIJM.IncentiveJourneyMilestone ->
  [DIJM.IncentiveJourneyMilestone] ->
  m ()
sendMilestoneWaivedOverlay merchantOpCityId driverId journey milestone _journeyMilestones = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let language = fromMaybe ENGLISH driver.language
  mOverlay <-
    CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory
      merchantOpCityId
      IJ.milestoneWaivedOverlayKey
      language
      Nothing
      Nothing
      Nothing
  whenJust mOverlay $ \overlay -> do
    rewardTypeLabel <-
      fromMaybe (IJ.englishDefaultRewardTypeLabel milestone.rewardType) . storedText
        <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (IncentiveJourney_RewardType milestone.rewardType)
    let applyTemplates = IJ.applyMilestoneOverlayTemplates journey milestone 0 rewardTypeLabel
        -- Keep DB actions / link (e.g. OPEN_LINK → incentive history). Do not overwrite with the overlay key.
        overlay' =
          overlay
            { DOverlay.title = fmap applyTemplates overlay.title,
              DOverlay.description = fmap applyTemplates overlay.description,
              DOverlay.okButtonText = fmap applyTemplates overlay.okButtonText,
              DOverlay.cancelButtonText = fmap applyTemplates overlay.cancelButtonText,
              DOverlay.toastMessage = fmap applyTemplates overlay.toastMessage
            }
    sendOverlay merchantOpCityId driver $ mkOverlayReq overlay'

mkDriverEvaluateHandle ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  m (IJ.IncentiveJourneyHandle m)
mkDriverEvaluateHandle driverId merchantId merchantOpCityId transporterConfig vehCategory mbServiceTier =
  pure
    IJ.IncentiveJourneyHandle
      { actor = IJ.DriverActor,
        loadJourneysByIds = CQJourney.findByIds IJ.DriverActor,
        loadMilestones = loadJourneyMilestones,
        dispatchReward = \journey ctx spec ->
          dispatchDriverReward
            driverId
            merchantId
            merchantOpCityId
            transporterConfig
            journey
            vehCategory
            mbServiceTier
            ctx
            spec,
        dispatchStreakEndReward = \journey campaignKey spec ->
          dispatchDriverStreakEndReward
            driverId
            merchantId
            merchantOpCityId
            transporterConfig
            journey
            vehCategory
            mbServiceTier
            campaignKey
            spec,
        mbOnMilestoneCompleted =
          Just $ \journey milestone journeyMilestones awarded ->
            void $
              withTryCatch "IncentiveJourney:sendMilestoneCompletedOverlay" $
                sendMilestoneCompletedOverlay
                  merchantOpCityId
                  driverId
                  journey
                  milestone
                  journeyMilestones
                  awarded,
        mbOnMgOptInCleared = Just clearDriverCampaignMembership,
        buildMetricContext = MetricBag.buildMetricContext,
        -- Daily settle reads that closed day's LTS key and raise-only splits it by
        -- each milestone. Weekly / Monthly return Nothing: their rows are folded one
        -- closed day at a time before settle, and settle keeps that accumulated bag.
        mbSettleOnlineMinutesCap =
          Just $ \personId _cjmId periodKey campaignStartDate ->
            DriverOnlineHours.ltsOnlineIntervalsForClosedPeriod
              merchantId
              (cast personId)
              periodKey
              campaignStartDate
      }

-- | Drop one CJM from IJCampaign tag (+ AA reconcile when the tag matched).
-- Shared by dashboard/UI ServiceHandle.clearCampaignMembership and bulk unassign.
clearDriverCampaignMembership ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HedisLTSFlowEnv r
  ) =>
  Id IJCommon.Person ->
  Id DCJM.CohortJourneyMapping ->
  m ()
clearDriverCampaignMembership personId cjmId = do
  matched <- MgCampaignSync.clearMgOptedInOnDriverInfo personId cjmId
  when matched $ FDS.onCampaignMembershipCleared (cast personId) (cast cjmId)

-- | Full unassign DB/tag side effects for one (person, cjm): disable UCM, then
-- tag/AA cleanup. Assignment cache is intentionally not cleared here — bulk
-- clears once per distinct person at chunk end (same as bulk assign). Single
-- dashboard unassign uses Core.unassignUser → handle.clearAssignmentCacheByPersonId.
unassignDriverCohortMembership ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HedisLTSFlowEnv r,
    IJBeamFlow.BeamFlow m r
  ) =>
  Id IJCommon.Person ->
  Id DCJM.CohortJourneyMapping ->
  m ()
unassignDriverCohortMembership personId cjmId = do
  QUCMExtra.disableUserCohortMapping personId cjmId
  clearDriverCampaignMembership personId cjmId

-- | Kafka RIDE_EVENTS journey evaluation (not HTTP EndRide).
evaluateDriverJourney ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  IncentiveMetrics.RideIncentiveDeltas ->
  m ()
evaluateDriverJourney driverId merchantId merchantOpCityId transporterConfig vehCategory mbServiceTier _mbEntityId mbPickupSpecialLocationId mbDropSpecialLocationId timeBoundReferenceUtc rideDeltas = do
  ijHandle <-
    mkDriverEvaluateHandle
      driverId
      merchantId
      merchantOpCityId
      transporterConfig
      vehCategory
      mbServiceTier
  let input =
        IJ.EvaluateInput
          { personId = cast driverId,
            merchantId = cast merchantId,
            merchantOperatingCityId = cast merchantOpCityId,
            timeBoundReferenceUtc = timeBoundReferenceUtc,
            timeDiffFromUtc = transporterConfig.timeDiffFromUtc,
            rideDeltas = toLibDeltas rideDeltas,
            mbPickupSpecialLocationId = mbPickupSpecialLocationId,
            mbDropSpecialLocationId = mbDropSpecialLocationId,
            mbRideVehicleCategory = Just (show vehCategory),
            mbRideServiceTierType = show <$> mbServiceTier
          }
  IJ.evaluateIncentiveJourneys ijHandle input

-- | Consumer-side (IJ_BEHAVIOR_TICK_CONSUMER): full bag + JsonLogic + stats upsert.
-- Do not call from app HTTP — use 'publishBehaviorMetricTick' after BT bump.
evaluateDriverBehaviorTick ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Maybe DTV.VehicleCategory ->
  UTCTime ->
  m ()
evaluateDriverBehaviorTick driverId merchantId merchantOpCityId transporterConfig mbVehCategory timeBoundReferenceUtc = do
  vehCategory <-
    case mbVehCategory of
      Just vc -> pure vc
      Nothing -> do
        mbVeh <- QVeh.findById driverId
        pure $ fromMaybe DTV.AUTO_CATEGORY ((.category) =<< mbVeh)
  let mbServiceTier = Nothing
  ijHandle <-
    mkDriverEvaluateHandle
      driverId
      merchantId
      merchantOpCityId
      transporterConfig
      vehCategory
      mbServiceTier
  IJ.evaluateBehaviorJourneys
    ijHandle
    IJ.BehaviorEvaluateInput
      { personId = cast driverId,
        merchantId = cast merchantId,
        merchantOperatingCityId = cast merchantOpCityId,
        timeBoundReferenceUtc = timeBoundReferenceUtc,
        timeDiffFromUtc = transporterConfig.timeDiffFromUtc,
        mbRideVehicleCategory = Just (show vehCategory)
      }

-- | Stats-sync + closed-period settle (no mid-period reward). Used by IJ_BEHAVIOR_TICK_CONSUMER.
syncDriverBehaviorMetricTick ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  UTCTime ->
  [Text] ->
  Text ->
  Int ->
  m ()
syncDriverBehaviorMetricTick driverId merchantId merchantOpCityId transporterConfig occurredAt cjmIds metricOrAction delta = do
  mbVeh <- QVeh.findById driverId
  let vehCategory = fromMaybe DTV.AUTO_CATEGORY ((.category) =<< mbVeh)
  ijHandle <-
    mkDriverEvaluateHandle
      driverId
      merchantId
      merchantOpCityId
      transporterConfig
      vehCategory
      Nothing
  IJ.syncBehaviorMetricAndSettle
    ijHandle
    (cast driverId)
    (cast merchantId)
    (cast merchantOpCityId)
    transporterConfig.timeDiffFromUtc
    occurredAt
    cjmIds
    metricOrAction
    delta
    (Just (show vehCategory))

-- | Legacy ClickHouse ping sync. /driver/onlineTime/refresh no longer calls this: campaign
-- onlineMinutes come from LTS via syncTodayLtsOnlineMinutesToCampaign. Kept until the
-- ClickHouse online-time APIs are removed. Do not call it alongside the LTS sync — the two
-- interval sets use different shapes and merging them overcounts.
syncTodayPingOnlineMinutesToCampaign ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    HedisFlow m r,
    HedisLTSFlowEnv r,
    IJBeamFlow.BeamFlow m r,
    Metrics.CoreMetrics m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    MonadMask m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Maybe (Id DCJM.CohortJourneyMapping) -> -- only this campaign; Nothing = every tracking campaign
  [(UTCTime, UTCTime)] -> -- merchant-local credited intervals new since the last refresh
  Maybe UTCTime -> -- watermark to advance only after this sync stores the slice
  m ()
syncTodayPingOnlineMinutesToCampaign driverId merchantId merchantOpCityId transporterConfig mbOnlyCjmId intervals mbWatermark = do
  result <- try @_ @SomeException $
    Hedis.withWaitAndLockRedis ("IJ:onlineMinutesSyncLock:" <> driverId.getId) 10 5000 $ do
      now <- getCurrentTime
      let tz = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
          localNow = addUTCTime tz now
          splitAtMidnight (s, e) =
            let nextMidnight = UTCTime (addDays 1 (utctDay s)) 0
             in if e <= nextMidnight then [(s, e)] else (s, nextMidnight) : splitAtMidnight (nextMidnight, e)
          pieces = concatMap splitAtMidnight intervals
          -- New intervals (they may reach back into yesterday) grouped by the campaign's period
          -- key; each period's minutes are recomputed from its cached union (no CH, no re-scan).
          byPeriod mkKey = Map.toList (Map.fromListWith (<>) [(mkKey s, [(s, e)]) | (s, e) <- pieces])
          -- The period set is shared by every campaign (keyed per driver + period), so it always
          -- gets the full slice; only what this campaign credits is clipped to when it is eligible
          -- (catch-up can reach back before its start / the driver's opt-in period).
          clipFrom startLocal = mapMaybe (\(s, e) -> let s' = max s startLocal in if s' < e then Just (s', e) else Nothing)
      -- Grouped by each interval's own period key, so a fork that runs after midnight still
      -- stores the slice the refresh accepted.
      unless (null intervals) $ do
        mbPerson <- QPerson.findById driverId
        case mbPerson >>= (.driverTag) of
          Nothing -> pure ()
          Just tags -> do
            let memberships =
                  filter (\m -> maybe True ((== m.cjmId) . getId) mbOnlyCjmId) $
                    CampaignBehaviorBump.membershipsFromPersonTags (YUtils.filterExpiredTags' now tags)
            assignments <- findAssignmentsByUserId driverId
            let creditableFromByCjm =
                  Map.fromList [(a.cohortJourneyMapping.id.getId, startLocal) | a <- assignments, Just startLocal <- [creditableFromLocal a]]
            trackingCjmIds <- fmap catMaybes $
              forM memberships $ \m -> do
                mbControls <- getCampaignControls (Id m.cjmId)
                let mbFrom = case m.linkType of
                      DCJM.OptIn -> Map.lookup m.cjmId creditableFromByCjm
                      DCJM.Assigned -> (.campaignStartDate) <$> mbControls
                case (mbControls, mbFrom) of
                  (Just controls, Just creditableFrom)
                    | controls.enabled && controls.trackBehaviorMetrics -> do
                      let cjmId = Id m.cjmId
                          tbKeys = nub m.timeBoundKeys
                      case tbKeys of
                        [] -> pure Nothing
                        (primary : rest) -> do
                          forM_ (byPeriod (mkBehaviorPeriodKey controls)) $ \(periodKey, newIvals) -> do
                            periodIvals <- clipFrom creditableFrom <$> DriverOnlineTime.unionCampaignPeriodIntervalsStored driverId controls.campaignStartDate periodKey newIvals
                            unless (null periodIvals) $ do
                              let (ins, _out) = IJ.onlineMinutesInsideOutsideIntervals controls.timeBounds periodIvals
                              -- Raise-only: the summed inside floor must never drop below what was shown.
                              prevTotal <- BMRedis.getCampaignBehaviorMetrics BMRedis.OnlineMinutes (cast driverId) cjmId periodKey tbKeys
                              BMRedis.setCampaignBehaviorMetric BMRedis.OnlineMinutes (cast driverId) cjmId periodKey primary (max prevTotal (max 0 ins))
                              forM_ rest $ \tbKey ->
                                BMRedis.setCampaignBehaviorMetric BMRedis.OnlineMinutes (cast driverId) cjmId periodKey tbKey 0
                          pure (Just m.cjmId)
                  _ -> pure Nothing
            unless (null trackingCjmIds) $ do
              let tracked =
                    filter
                      (\a -> a.cohortJourneyMapping.id.getId `elem` trackingCjmIds)
                      assignments
              forM_ tracked $ \assignment -> do
                let cjm = assignment.cohortJourneyMapping
                whenJust (if cjm.enabled then creditableFromLocal assignment else Nothing) $ \creditableFrom -> do
                  journeys <- CQJourney.findByIds IJ.DriverActor [cjm.journeyId]
                  forM_ journeys $ \journey -> do
                    milestones <- loadJourneyMilestones journey.id
                    let mkStatsKey localTime =
                          Period.mkJourneyPeriodKeyWithStart localTime (Convert.toLibPeriodType journey.journeyType) cjm.startDate
                    forM_ (byPeriod mkStatsKey) $ \(periodKey, newIvals) -> do
                      periodIvals <- clipFrom creditableFrom <$> DriverOnlineTime.unionCampaignPeriodIntervalsStored driverId cjm.startDate periodKey newIvals
                      unless (null periodIvals) $
                        StatsSync.syncOnlineMinutesSplitToStats
                          IJ.DriverActor
                          (cast driverId)
                          (cast merchantId)
                          (cast merchantOpCityId)
                          journey
                          cjm
                          milestones
                          (maybe localNow fst (listToMaybe newIvals)) -- a time inside that period (selects its row)
                          periodIvals
      -- Advance only after the period set / metrics write succeeded. A pod kill before this
      -- leaves the watermark unmoved so the next refresh re-delivers the same pings.
      whenJust mbWatermark $ DriverOnlineTime.setOnlinePingWatermark driverId
  case result of
    Right () -> pure ()
    Left err ->
      logError $
        "IncentiveJourney syncTodayPingOnlineMinutes failed for driver "
          <> driverId.getId
          <> ": "
          <> T.pack (displayException err)

-- | /driver/onlineHours: write today's LTS hour-bucket onlineMinutes into campaign ij:bm
-- and per-milestone stats. Intervals are the absolute totals for today (not a delta),
-- unioned into an LTS-only period set so Weekly / Monthly keep earlier days and a repeat
-- call cannot add the same minutes again. Writes are raise-only. Errors are swallowed so
-- the read API still returns today's totals.
syncTodayLtsOnlineMinutesToCampaign ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    HedisFlow m r,
    HedisLTSFlowEnv r,
    IJBeamFlow.BeamFlow m r,
    Metrics.CoreMetrics m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    MonadMask m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Maybe (Id DCJM.CohortJourneyMapping) ->
  [(UTCTime, UTCTime)] ->
  m Bool
syncTodayLtsOnlineMinutesToCampaign = syncLtsOnlineMinutesToCampaign Nothing

-- Live /driver/onlineHours stays gated on the driver's current campaign tag.
-- Week/month fold passes the assignment so a closed day can be banked before the
-- list fork has written that Assigned tag. True means the requested campaign was
-- credited, or it does not track online minutes. False means a required write was skipped.
syncLtsOnlineMinutesToCampaign ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    HedisFlow m r,
    HedisLTSFlowEnv r,
    IJBeamFlow.BeamFlow m r,
    Metrics.CoreMetrics m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    MonadMask m
  ) =>
  Maybe IJ.JourneyAssignment ->
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Maybe (Id DCJM.CohortJourneyMapping) ->
  [(UTCTime, UTCTime)] ->
  m Bool
syncLtsOnlineMinutesToCampaign mbHistoricalAssignment driverId merchantId merchantOpCityId transporterConfig mbOnlyCjmId intervals = do
  result <- try @_ @SomeException $
    Hedis.withWaitAndLockRedis ("IJ:onlineMinutesSyncLock:" <> driverId.getId) 10 5000 $ do
      now <- getCurrentTime
      let tz = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
          localNow = addUTCTime tz now
          splitAtMidnight (s, e) =
            let nextMidnight = UTCTime (addDays 1 (utctDay s)) 0
             in if e <= nextMidnight then [(s, e)] else (s, nextMidnight) : splitAtMidnight (nextMidnight, e)
          pieces = concatMap splitAtMidnight intervals
          byPeriod mkKey = Map.toList (Map.fromListWith (<>) [(mkKey s, [(s, e)]) | (s, e) <- pieces])
          clipFrom startLocal = mapMaybe (\(s, e) -> let s' = max s startLocal in if s' < e then Just (s', e) else Nothing)
      if null intervals
        then pure True
        else do
          memberships <-
            filter (\m -> maybe True ((== m.cjmId) . getId) mbOnlyCjmId) <$> case mbHistoricalAssignment of
              Just assignment -> do
                let cjm = assignment.cohortJourneyMapping
                milestones <- loadJourneyMilestones cjm.journeyId
                pure
                  [ CampaignTag.CampaignMembership
                      { cjmId = cjm.id.getId,
                        linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType,
                        timeBoundKeys = CampaignTag.mkTimeBoundKeysFromMilestones milestones
                      }
                  ]
              Nothing -> do
                mbPerson <- QPerson.findById driverId
                pure $
                  maybe
                    []
                    (CampaignBehaviorBump.membershipsFromPersonTags . YUtils.filterExpiredTags' now)
                    (mbPerson >>= (.driverTag))
          assignments <- case mbHistoricalAssignment of
            Just assignment -> pure [assignment]
            Nothing -> findAssignmentsByUserId driverId
          let creditableFromByCjm =
                Map.fromList [(a.cohortJourneyMapping.id.getId, startLocal) | a <- assignments, Just startLocal <- [creditableFromLocal a]]
          trackingCjmIds <- fmap catMaybes $
            forM memberships $ \m -> do
              mbControls <- getCampaignControls (Id m.cjmId)
              let mbFrom = case m.linkType of
                    DCJM.OptIn -> Map.lookup m.cjmId creditableFromByCjm
                    DCJM.Assigned -> (.campaignStartDate) <$> mbControls
              case (mbControls, mbFrom) of
                (Just controls, Just creditableFrom)
                  | controls.enabled && controls.trackBehaviorMetrics -> do
                    let cjmId = Id m.cjmId
                        tbKeys = nub m.timeBoundKeys
                    case tbKeys of
                      [] -> pure Nothing
                      (primary : rest) -> do
                        forM_ (byPeriod (mkBehaviorPeriodKey controls)) $ \(periodKey, newIvals) -> do
                          periodIvals <- clipFrom creditableFrom <$> DriverOnlineHours.unionLtsPeriodIntervalsStored driverId controls.campaignStartDate periodKey newIvals
                          unless (null periodIvals) $ do
                            let (ins, _out) = IJ.onlineMinutesInsideOutsideIntervals controls.timeBounds periodIvals
                            prevTotal <- BMRedis.getCampaignBehaviorMetrics BMRedis.OnlineMinutes (cast driverId) cjmId periodKey tbKeys
                            BMRedis.setCampaignBehaviorMetric BMRedis.OnlineMinutes (cast driverId) cjmId periodKey primary (max prevTotal (max 0 ins))
                            forM_ rest $ \tbKey ->
                              BMRedis.setCampaignBehaviorMetric BMRedis.OnlineMinutes (cast driverId) cjmId periodKey tbKey 0
                        pure (Just m.cjmId)
                _ -> pure Nothing
          unless (null trackingCjmIds) $ do
            let tracked =
                  filter
                    (\a -> a.cohortJourneyMapping.id.getId `elem` trackingCjmIds)
                    assignments
            forM_ tracked $ \assignment -> do
              let cjm = assignment.cohortJourneyMapping
              whenJust (if cjm.enabled then creditableFromLocal assignment else Nothing) $ \creditableFrom -> do
                journeys <- CQJourney.findByIds IJ.DriverActor [cjm.journeyId]
                forM_ journeys $ \journey -> do
                  milestones <- loadJourneyMilestones journey.id
                  let mkStatsKey localTime =
                        Period.mkJourneyPeriodKeyWithStart localTime (Convert.toLibPeriodType journey.journeyType) cjm.startDate
                  forM_ (byPeriod mkStatsKey) $ \(periodKey, newIvals) -> do
                    periodIvals <- clipFrom creditableFrom <$> DriverOnlineHours.unionLtsPeriodIntervalsStored driverId cjm.startDate periodKey newIvals
                    unless (null periodIvals) $
                      StatsSync.syncOnlineMinutesSplitToStats
                        IJ.DriverActor
                        (cast driverId)
                        (cast merchantId)
                        (cast merchantOpCityId)
                        journey
                        cjm
                        milestones
                        (maybe localNow fst (listToMaybe newIvals))
                        periodIvals
          case mbOnlyCjmId of
            Nothing -> pure True
            Just onlyId ->
              if onlyId.getId `elem` trackingCjmIds
                then pure True
                else do
                  mbControls <- getCampaignControls onlyId
                  pure $ not (maybe False (\controls -> controls.enabled && controls.trackBehaviorMetrics) mbControls)
  case result of
    Right credited -> pure credited
    Left err -> do
      logError $
        "IncentiveJourney syncTodayLtsOnlineMinutes failed for driver "
          <> driverId.getId
          <> ": "
          <> T.pack (displayException err)
      pure False

-- | Weekly / Monthly: fold each closed LTS day into the open period row once.
-- Does not add minutes onto the stored total. The day's hour buckets are unioned into
-- the period interval set and minutes are recomputed, then written raise-only.
-- A missing LTS key leaves the row unchanged and is retried later. A day is marked
-- folded only after that campaign's write succeeds, so a skipped sync cannot hide the day.
-- Returns (campaign, period) pairs whose fold is incomplete (unreadable hours or a failed write).
-- Only the last 7 closed days are considered: LTS drops older day keys.
foldClosedLtsDaysIntoWeekMonthPeriods ::
  ( JourneyRewardDispatchFlow m r,
    Metrics.CoreMetrics m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    MonadMask m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  [IJ.JourneyAssignment] ->
  m [(Id DCJM.CohortJourneyMapping, Text)]
foldClosedLtsDaysIntoWeekMonthPeriods driverId merchantId merchantOpCityId transporterConfig assignments = do
  localNow <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let today = utctDay localNow
      closedDays = [addDays (-7) today .. addDays (-1) today]
  fmap (nub . concat) $
    forM assignments $ \assignment -> do
      let cjm = assignment.cohortJourneyMapping
      if not cjm.enabled
        then pure []
        else
          maybe
            (pure [])
            ( \creditableFrom -> do
                journeys <- CQJourney.findByIds IJ.DriverActor [cjm.journeyId]
                fmap concat $
                  forM journeys $ \journey ->
                    if journey.journeyType /= DIJ.Weekly && journey.journeyType /= DIJ.Monthly
                      then pure []
                      else do
                        mbDone <- Hedis.withCrossAppRedis $ Hedis.get (IJ.settleDoneKey driverId.getId cjm.id.getId)
                        dayOk <-
                          forM closedDays $ \day ->
                            if UTCTime day 0 < UTCTime (utctDay creditableFrom) 0
                              then pure ("", True)
                              else do
                                let periodKey =
                                      Period.mkJourneyPeriodKeyWithStart
                                        (UTCTime day 0)
                                        (Convert.toLibPeriodType journey.journeyType)
                                        cjm.startDate
                                    foldKey = ltsFoldedDayKey driverId cjm.id periodKey day
                                alreadyFolded <- Hedis.withCrossAppRedis $ Hedis.get foldKey
                                let settled = maybe False (periodKey <=) (mbDone :: Maybe Text)
                                if alreadyFolded == Just ("1" :: Text) || settled
                                  then pure (periodKey, True)
                                  else do
                                    mbDay <- DriverOnlineHours.getLtsDayOnlineTimeIfPresent merchantId driverId day
                                    case mbDay of
                                      Nothing -> pure (periodKey, True)
                                      Just dayOnline
                                        | DriverOnlineHours.ltsHoursMissing dayOnline -> do
                                          logError $
                                            "LTS online hours missing hour buckets for week/month fold driver="
                                              <> driverId.getId
                                              <> " day="
                                              <> T.pack (show day)
                                          pure (periodKey, False)
                                        | otherwise -> do
                                          let clipFrom startLocal =
                                                mapMaybe
                                                  ( \(s, e) ->
                                                      let s' = max s startLocal
                                                       in if s' < e then Just (s', e) else Nothing
                                                  )
                                              intervals =
                                                clipFrom creditableFrom $
                                                  DriverOnlineHours.hourBucketIntervals day dayOnline.hourlySeconds
                                          synced <-
                                            if null intervals
                                              then pure True
                                              else
                                                syncLtsOnlineMinutesToCampaign
                                                  (Just assignment)
                                                  driverId
                                                  merchantId
                                                  merchantOpCityId
                                                  transporterConfig
                                                  (Just cjm.id)
                                                  intervals
                                          if synced
                                            then do
                                              Hedis.withCrossAppRedis $
                                                Hedis.setExp foldKey ("1" :: Text) ltsFoldedDayTtl
                                              pure (periodKey, True)
                                            else pure (periodKey, False)
                        pure [(cjm.id, periodKey) | (periodKey, ok) <- dayOk, not ok]
            )
            (creditableFromLocal assignment)

ltsFoldedDayKey :: Id DP.Person -> Id DCJM.CohortJourneyMapping -> Text -> Day -> Text
ltsFoldedDayKey driverId cjmId periodKey day =
  "driver-offer:LtsFoldedDay:{" <> driverId.getId <> "}:" <> cjmId.getId <> ":" <> periodKey <> ":" <> T.pack (show day)

ltsFoldedDayTtl :: Redis.ExpirationTime
ltsFoldedDayTtl = 3024000

-- | Earliest local time an assignment's online minutes may be credited from: the campaign
-- start, and for OptIn the start of the opt-in period the driver opted into (a catch-up refresh
-- must not credit an earlier period). Nothing for an OptIn without an opt-in stamp.
creditableFromLocal :: IJ.JourneyAssignment -> Maybe UTCTime
creditableFromLocal assignment =
  let cjm = assignment.cohortJourneyMapping
   in case fromMaybe DCJM.Assigned cjm.campaignUserLinkType of
        DCJM.Assigned -> Just cjm.startDate
        DCJM.OptIn -> do
          ucm <- assignment.userCohortMapping
          optedInLocal <- ucm.optedInAt
          let cadence = fromMaybe DCJM.Daily ucm.optInPeriod
              periodEndDay = utctDay (IJ.optInPeriodExclusiveEnd optedInLocal cadence (Just cjm.startDate))
              periodDays = case cadence of
                DCJM.Daily -> 1
                DCJM.Weekly -> 7
          pure $ max cjm.startDate (UTCTime (addDays (negate periodDays) periodEndDay) 0)

-- | Homescreen list: sole closed-period settle path (fork).
-- Steady state (already caught up): Redis GET of done-watermark per CJM → no
-- milestone load / vehicle / evaluate-handle / DB settle. Catch-up only when
-- watermark lags (incl. final day during post-end grace).
-- Does not bank open ONLINE minutes (live onlineMinutes come from /driver/onlineHours).
forkSettleClosedPeriodsForList ::
  ( JourneyRewardDispatchFlow m r,
    Metrics.CoreMetrics m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    MonadMask m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  m ()
forkSettleClosedPeriodsForList driverId merchantId merchantOpCityId transporterConfig =
  fork "IncentiveJourney:listSettleClosedPeriods" $ do
    -- No open-session onlineMinutes flush here: kill/relaunch must not bank toggle
    -- wall-clock. Live onlineMinutes come from /driver/onlineHours (LTS).
    -- Daily settle re-reads that closed day's LTS key. Weekly / Monthly fold each
    -- closed LTS day into the period row once, then settle keeps that bag.
    localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
    assignments <- findAssignmentsByUserId driverId
    foldResult <-
      try @_ @SomeException $
        foldClosedLtsDaysIntoWeekMonthPeriods driverId merchantId merchantOpCityId transporterConfig assignments
    incompleteWeekMonthPeriods <- case foldResult of
      Right periods -> pure periods
      Left err -> do
        logError $
          "IncentiveJourney week/month LTS day fold failed for driver "
            <> driverId.getId
            <> ": "
            <> T.pack (displayException err)
        -- Unknown which day failed: hold every week/month campaign until the next list fold.
        pure [(assignment.cohortJourneyMapping.id, "") | assignment <- assignments]
    -- Cheap scan: journeys + done-watermark only. Collect CJMs that still need settle.
    pendingWork <-
      fmap concat $
        forM assignments $ \assignment -> do
          let cjm = assignment.cohortJourneyMapping
          if not cjm.enabled
            then pure []
            else do
              journeys <- CQJourney.findByIds IJ.DriverActor [cjm.journeyId]
              fmap concat $
                forM journeys $ \journey -> do
                  let endExclusive = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
                      graceEnd = addUTCTime (3 * 24 * 3600) endExclusive
                      canSettle =
                        IJ.isJourneyWindowActiveFor localTime journey cjm
                          || (localTime >= endExclusive && localTime < graceEnd)
                      foldFailedEntirely =
                        (journey.journeyType == DIJ.Weekly || journey.journeyType == DIJ.Monthly)
                          && (cjm.id, "") `elem` incompleteWeekMonthPeriods
                  if not canSettle || foldFailedEntirely
                    then pure []
                    else do
                      let doneKey = IJ.settleDoneKey driverId.getId cjm.id.getId
                      mbDone <- Hedis.withCrossAppRedis $ Hedis.get doneKey
                      let pending =
                            IJ.pendingClosedPeriodKeysAfterDone localTime journey cjm mbDone
                          pendingFoldIncomplete =
                            any (\periodKey -> (cjm.id, periodKey) `elem` incompleteWeekMonthPeriods) pending
                      pure [(journey, cjm) | not (null pending) && not pendingFoldIncomplete]
    -- Hot path: nothing pending → fork ends here (no vehicle / handle / milestones).
    unless (null pendingWork) $ do
      mbVeh <- QVeh.findById driverId
      let vehCategory = fromMaybe DTV.AUTO_CATEGORY ((.category) =<< mbVeh)
      ijHandle <-
        mkDriverEvaluateHandle
          driverId
          merchantId
          merchantOpCityId
          transporterConfig
          vehCategory
          Nothing
      forM_ pendingWork $ \(journey, cjm) -> do
        milestones <- loadJourneyMilestones journey.id
        IJ.settleClosedPeriodIfNeeded
          ijHandle
          (cast driverId)
          (cast merchantId)
          (cast merchantOpCityId)
          localTime
          journey
          cjm
          milestones

-- | Non-blocking list fork: ensure Assigned IJCampaign tags (never written on assign/bulk).
-- Tag expiry = min(UCM.validTill, streak end) so Unbounded timeBounds cannot keep
-- cancel/AA/pooling alive after the campaign or assignment ends.
-- Also clears tags for CJMs no longer in active assignments. OptIn tags left to their own expiry.
forkEnsureAssignedCampaignTags ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HedisFlow m r,
    HedisLTSFlowEnv r,
    IJBeamFlow.BeamFlow m r,
    Metrics.HasCoreMetrics r
  ) =>
  Id DP.Person ->
  m ()
forkEnsureAssignedCampaignTags driverId =
  fork "IncentiveJourney:ensureAssignedCampaignTags" $ do
    mbPerson <- QPerson.findById driverId
    localNow <- case mbPerson of
      Just person -> localNowForPersonCity person.merchantOperatingCityId
      Nothing -> getCurrentTime
    let memberships = maybe [] CampaignBehaviorBump.membershipsFromPersonTags ((.driverTag) =<< mbPerson)
    assignments <- findAssignmentsByUserId driverId
    let activeCjmIds = [a.cohortJourneyMapping.id.getId | a <- assignments, a.cohortJourneyMapping.enabled]
        staleMemberships = filter (\m -> m.cjmId `notElem` activeCjmIds) memberships
        personId = cast driverId :: Id IJCommon.Person
    -- Drop perks for expired/disabled UCMs still lingering on person tags.
    forM_ staleMemberships $ \m ->
      clearDriverCampaignMembership personId (Id m.cjmId)
    existingControlsCjmIds <-
      fmap catMaybes $
        forM memberships $ \m -> do
          if m.cjmId `elem` activeCjmIds
            then do
              mbControls <- getCampaignControls (Id m.cjmId)
              pure $
                if maybe False (Mg.valueHasControlFeatures . (.controlFeatures)) mbControls
                  then Just m.cjmId
                  else Nothing
            else pure Nothing
    let assignedActive =
          [ a
            | a <- assignments,
              let cjm = a.cohortJourneyMapping,
              cjm.enabled,
              fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.Assigned
          ]
    -- Upsert with boundary expiry (refresh fixes older tags written with no expiry).
    payloadRows <-
      fmap catMaybes $
        forM assignedActive $ \a -> do
          let cjm = a.cohortJourneyMapping
          mbJourney <- CQJourney.findById IJ.DriverActor cjm.journeyId
          case mbJourney of
            Nothing -> pure Nothing
            Just journey -> do
              let streakEnd = IJ.computeStreakEndDate cjm.startDate cjm.streakRange journey.journeyType
              -- Outside live window [start, end): do not (re)write; clear leftovers from early/late sync.
              if localNow < cjm.startDate || localNow >= streakEnd
                then do
                  when (cjm.id.getId `elem` map (.cjmId) memberships) $
                    clearDriverCampaignMembership personId cjm.id
                  pure Nothing
                else do
                  milestones <- loadJourneyMilestones journey.id
                  let ucmTill = maybe streakEnd (.validTill) a.userCohortMapping
                      tagExpiry = min ucmTill streakEnd
                  pure $
                    case CampaignSync.mkHotPathSync localNow journey cjm milestones True (Just tagExpiry) of
                      Nothing -> Nothing
                      Just p -> Just (p, Mg.cjmHasControlFeatures cjm)
    let payloads = map fst payloadRows
        controlsIds = [p.membership.cjmId | (p, hasControls) <- payloadRows, hasControls]
        -- Prefer refreshing the controls tag already on the person; else first controls payload.
        selectedControls =
          case find (\p -> p.membership.cjmId `elem` existingControlsCjmIds) payloads of
            Just p -> [p]
            Nothing ->
              case listToMaybe [p | p <- payloads, p.membership.cjmId `elem` controlsIds] of
                Just p | null existingControlsCjmIds -> [p]
                _ -> []
        behaviourPayloads =
          filter (\p -> p.membership.cjmId `notElem` controlsIds) payloads
        selectedPayloads = behaviourPayloads <> selectedControls
    case selectedPayloads of
      [] -> pure ()
      ps -> do
        MgCampaignSync.syncCampaignMembershipBatch personId ps
        -- AA rewrite clears driver toggles. Only re-apply when a controls membership is
        -- newly gained on this ensure (first join / slot switch). Opt-in already
        -- reconciles once via syncCampaignMembership; unassign uses onCampaignMembershipCleared.
        let newlyGainedControls = [cid | cid <- controlsIds, cid `notElem` existingControlsCjmIds]
        unless (null newlyGainedControls) $ do
          let mbSnap =
                ((.snapshot) <$> find (\p -> p.membership.cjmId `elem` controlsIds) ps)
                  <|> ((.snapshot) <$> listToMaybe ps)
          FDS.reconcileAutoAssignAfterMgSync personId mbSnap

-- No assignment / bag / stats work here (that would hit the app pod). Consumer loads
-- assignments and no-ops when empty — same isolation as ride-end → RIDE_EVENTS_CONSUMER.
publishBehaviorMetricTick ::
  ( MonadFlow m,
    HedisFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  m ()
publishBehaviorMetricTick driverId merchantId merchantOpCityId actionType =
  fork "IncentiveJourney:publishBehaviorMetricTick" $
    BehaviorTickPublisher.publishBehaviorMetricTick driverId merchantId merchantOpCityId actionType

-- | Gated ij:bm bump for campaign members; publishes BehaviourMetricTick only when a key was written.
-- metricName: onlineMinutes | rrReceived | rrAccepted | dxCancel | dafCancel
-- rrReceived: Redis INCR every SRD batch send; Kafka/stats sync only every N bumps (hot SRD path).
-- No once-keys — accept/cancel single-count via domain gates; each batch send counts for rrReceived.
bumpCampaignBehaviorMetric ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HedisFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Seconds ->
  Text ->
  Int ->
  Text ->
  m ()
bumpCampaignBehaviorMetric driverId merchantId merchantOpCityId timeDiffFromUtc metricName delta actionType =
  fork "IncentiveJourney:bumpCampaignBehaviorMetric" $ do
    case parseCampaignMetric metricName of
      Nothing -> pure ()
      Just metric -> do
        localTime <- getLocalCurrentTime timeDiffFromUtc
        bumpedCjmIds <- CampaignBehaviorBump.bumpIfCampaignMemberDetailed driverId metric delta localTime
        publishAfterCampaignBump driverId merchantId merchantOpCityId metricName delta actionType metric bumpedCjmIds

-- | SRD / pool hot path: memberships already parsed from DriverPoolResult.driverTags.
-- Empty memberships → no fork / no Person read. Same Redis + tick behaviour as bumpCampaignBehaviorMetric.
bumpCampaignBehaviorMetricFromMemberships ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HedisFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Seconds ->
  Text ->
  Int ->
  Text ->
  [CampaignTag.CampaignMembership] ->
  m ()
bumpCampaignBehaviorMetricFromMemberships _driverId _merchantId _merchantOpCityId _timeDiffFromUtc _metricName _delta _actionType [] = pure ()
bumpCampaignBehaviorMetricFromMemberships driverId merchantId merchantOpCityId timeDiffFromUtc metricName delta actionType memberships =
  fork "IncentiveJourney:bumpCampaignBehaviorMetric" $ do
    case parseCampaignMetric metricName of
      Nothing -> pure ()
      Just metric -> do
        localTime <- getLocalCurrentTime timeDiffFromUtc
        bumpedCjmIds <-
          CampaignBehaviorBump.bumpIfCampaignMemberDetailedFromMemberships driverId memberships metric delta localTime
        publishAfterCampaignBump driverId merchantId merchantOpCityId metricName delta actionType metric bumpedCjmIds

-- | Ride quote respond path: city bt: counters + IJ campaign Accept bump (rrAccepted).
-- Attribution in Lib.BehaviorTracker.CampaignQuote — Domain must not call bump with raw strings.
-- Lives here (not DriverPool) to avoid Coins → Wallet → DriverPool → IncentiveJourney cycle.
-- Shared-cab / other non-IJ flows keep DriverPool.recordQuoteResponseCounters only.
recordQuoteResponseAndCampaignMetrics ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HedisFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Seconds ->
  Id DP.Person ->
  DCommon.SearchRequestForDriverResponse ->
  m ()
recordQuoteResponseAndCampaignMetrics merchantId merchantOpCityId timeDiffFromUtc driverId response = do
  DriverPool.recordQuoteResponseCounters merchantOpCityId driverId response
  case response of
    DCommon.Accept ->
      let bump = BTQuote.quoteAcceptBump
       in bumpCampaignBehaviorMetric
            driverId
            merchantId
            merchantOpCityId
            timeDiffFromUtc
            bump.metric
            1
            bump.actionType
    _ -> pure ()

-- | Silent assign skips the SRD pool loop (batch becomes []), so rrReceived never runs there.
-- rrAccepted is bumped by recordQuoteResponseAndCampaignMetrics (Accept) on the
-- same silent-assign path — do not double-count here.
-- setInactiveBySTId + AlreadyAccepted prevent a later manual Accept from bumping again.
bumpCampaignSilentAssignMetrics ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HedisFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Seconds ->
  m ()
bumpCampaignSilentAssignMetrics driverId merchantId merchantOpCityId timeDiffFromUtc =
  fork "IncentiveJourney:bumpCampaignSilentAssignMetrics" $ do
    localTime <- getLocalCurrentTime timeDiffFromUtc
    recvCjmIds <- CampaignBehaviorBump.bumpIfCampaignMemberDetailed driverId BMRedis.RrReceived 1 localTime
    unless (null recvCjmIds) $ do
      let recvBump = BTQuote.quoteReceiveBump
      BehaviorTickPublisher.publishBehaviorMetricTickDetailed
        driverId
        merchantId
        merchantOpCityId
        recvBump.actionType
        (Just recvCjmIds)
        (Just recvBump.metric)
        (Just 1)

publishAfterCampaignBump ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HedisFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  Int ->
  Text ->
  BMRedis.CampaignBehaviorMetric ->
  [Text] ->
  m ()
publishAfterCampaignBump driverId merchantId merchantOpCityId metricName delta actionType metric bumpedCjmIds =
  unless (null bumpedCjmIds) $ do
    let recvBump = BTQuote.quoteReceiveBump
        publishMetric metName publishDelta act =
          BehaviorTickPublisher.publishBehaviorMetricTickDetailed
            driverId
            merchantId
            merchantOpCityId
            act
            (Just bumpedCjmIds)
            (Just metName)
            (Just publishDelta)
    case metric of
      BMRedis.RrReceived -> do
        mbFlush <- takeRrReceivedStatsSyncDelta driverId delta
        whenJust mbFlush $ \flushDelta ->
          publishMetric recvBump.metric flushDelta actionType
      BMRedis.OnlineMinutes ->
        -- Online ticks are frequent; do not drain rrReceived batch here.
        publishMetric metricName delta actionType
      _ -> do
        -- Accept/cancel: drain pending rrReceived (SRD batch path) and always publish a
        -- floor-sync tick. Silent-assign never touches the pending buffer — without this
        -- nudge, stats.rrReceived can lag ij:bm (e.g. Redis 2 / stats 1) while rates cap at 100.
        mbRrFlush <- takeRrReceivedStatsSyncDelta driverId 0
        publishMetric recvBump.metric (fromMaybe 0 mbRrFlush) BTQuote.quoteReceiveFlushActionType
        publishMetric metricName delta actionType

parseCampaignMetric :: Text -> Maybe BMRedis.CampaignBehaviorMetric
parseCampaignMetric name
  | name == BTOnline.onlineMinutesBump.metric = Just BMRedis.OnlineMinutes
  | name == BTQuote.quoteReceiveBump.metric = Just BMRedis.RrReceived
  | name == BTQuote.quoteAcceptBump.metric = Just BMRedis.RrAccepted
  | name == BTCancel.driverCancelBump.metric = Just BMRedis.DxCancel
  | name == BTCancel.customerCancelBump.metric = Just BMRedis.DafCancel
  | name == BTCancel.nudgeCancelBump.metric = Just BMRedis.NudgeCancel
  | otherwise = Nothing

-- | Accumulate rrReceived for stats sync. Returns Just flushedDelta when Kafka should fire.
-- delta=0 → only try to flush an existing pending buffer (used by other behaviour events).
takeRrReceivedStatsSyncDelta ::
  (MonadFlow m, CacheFlow m r, HedisFlow m r) =>
  Id DP.Person ->
  Int ->
  m (Maybe Int)
takeRrReceivedStatsSyncDelta driverId delta = do
  let key = BM.rrReceivedPendingSyncKey driverId.getId
      thresh = fromIntegral BM.rrReceivedStatsSyncThreshold :: Integer
      ttlSeconds = 24 * 3600
  -- Pending buffer INCR/EXPIRE/drain are primary-only (same dual-INCR trap as ij:bm counters).
  pending <-
    if delta > 0
      then Hedis.withCrossAppRedis $ Hedis.incrby Hedis.ApproxCounter key (fromIntegral delta)
      else do
        mbPending <- Hedis.withCrossAppRedis (Hedis.get key)
        pure $ fromMaybe (0 :: Integer) mbPending
  when (delta > 0) $
    void $ Hedis.withCrossAppRedis $ Hedis.expire key ttlSeconds
  let shouldFlush =
        if delta > 0
          then pending >= thresh
          else pending > 0
  if not shouldFlush
    then pure Nothing
    else do
      let lockKey = key <> ":flush"
      acquired <-
        Hedis.withCrossAppRedis $
          Hedis.setNxExpire lockKey 60 ("1" :: Text)
      if not acquired
        then pure Nothing
        else -- Atomic-ish drain: get n then incrby (-n) so concurrent incrbys survive
        -- (setExp 0 would overwrite them). Always release :flush so accept/cancel
        -- can drain again without waiting for the 60s lock TTL.
        flip finally (Hedis.withCrossAppRedis $ Hedis.del lockKey) $ do
          mbLatest <- Hedis.withCrossAppRedis (Hedis.get key)
          let n = fromMaybe (0 :: Integer) mbLatest
          when (n > 0) $
            void $ Hedis.withCrossAppRedis $ Hedis.incrby Hedis.ApproxCounter key (negate n)
          pure $
            if n > 0
              then Just (fromIntegral n)
              else Nothing

dispatchDriverReward ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DIJ.IncentiveJourney ->
  DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  IJ.RewardDispatchCtx ->
  IJ.RewardSpec ->
  m IJ.AwardResult
dispatchDriverReward driverId merchantId merchantOpCityId transporterConfig journey vehCategory mbServiceTier ctx spec =
  case spec.rewardKind of
    IJ.Coins ->
      case spec.rewardValue of
        Nothing -> do
          logInfo $
            "Journey milestone "
              <> ctx.milestoneId
              <> " has Coins rewardType but no rewardValue; skipping award"
          pure IJ.AwardSkipped
        Just coinsToAward | coinsToAward <= 0 -> do
          logInfo $
            "Journey milestone "
              <> ctx.milestoneId
              <> " has non-positive rewardValue; skipping award"
          pure IJ.AwardSkipped
        Just coinsToAward -> do
          awarded <-
            Coins.awardJourneyMilestoneCoins
              driverId
              merchantId
              merchantOpCityId
              journey.name
              spec.rewardExpirationAt
              coinsToAward
              (Just (ctx.cohortJourneyMappingId <> ":" <> ctx.milestoneId))
              vehCategory
              mbServiceTier
          when (awarded > 0) $ do
            Coins.updateDriverCoins driverId awarded transporterConfig.timeDiffFromUtc
            recordIncentiveJourneyLifetimeEarnings driverId (coinsToRupees transporterConfig awarded)
          logInfo $
            "Awarded "
              <> show awarded
              <> " coins for journey milestone "
              <> ctx.milestoneId
              <> " driver "
              <> driverId.getId
              <> " journey "
              <> journey.name
          if awarded > 0 then pure (IJ.Awarded awarded) else pure IJ.AwardSkipped
    IJ.Cash ->
      awardCashOrMgPayout
        driverId
        merchantId
        merchantOpCityId
        transporterConfig
        (milestoneCashReferenceId driverId ctx)
        ("Journey milestone " <> ctx.milestoneId)
        spec
        SLFW.walletReferenceIncentiveBonus
        "Cash"
    IJ.NetOffEarnings ->
      awardCashOrMgPayout
        driverId
        merchantId
        merchantOpCityId
        transporterConfig
        (milestoneCashReferenceId driverId ctx)
        ("Journey milestone " <> ctx.milestoneId)
        spec
        SLFW.walletReferenceMinimumGuaranteeBonus
        "NetOffEarnings"
    IJ.SubscriptionWaiveOff ->
      awardJourneySubscriptionWaiveOff driverId ("milestone " <> ctx.milestoneId <> " journey " <> journey.name) spec
    IJ.NoReward -> pure (IJ.Awarded 0)
    otherKind -> do
      logInfo $ show otherKind <> " reward deferred for journey milestone " <> ctx.milestoneId
      pure IJ.AwardSkipped

-- | Cash → IncentiveBonus; NetOff settle/streak payout → MinimumGuaranteeBonus.
-- Shared by milestone and streak-end; callers pass referenceId + log prefix.
awardCashOrMgPayout ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Text -> -- referenceId
  Text -> -- logPrefix
  IJ.RewardSpec ->
  Text -> -- walletRef
  Text -> -- label (Cash | NetOffEarnings)
  m IJ.AwardResult
awardCashOrMgPayout driverId merchantId merchantOpCityId transporterConfig referenceId logPrefix spec walletRef label =
  case spec.rewardValue of
    Nothing -> do
      logInfo $ logPrefix <> " " <> label <> " reward missing rewardValue; skipping"
      pure IJ.AwardSkipped
    Just amount | amount <= 0 -> do
      logInfo $ logPrefix <> " " <> label <> " reward non-positive; skipping"
      pure IJ.AwardSkipped
    Just amount ->
      awardJourneyCashPayout
        driverId
        merchantId
        merchantOpCityId
        transporterConfig
        referenceId
        amount
        walletRef

dispatchDriverStreakEndReward ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DIJ.IncentiveJourney ->
  DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  Text ->
  IJ.RewardSpec ->
  m IJ.AwardResult
dispatchDriverStreakEndReward driverId merchantId merchantOpCityId transporterConfig journey vehCategory mbServiceTier campaignKey spec =
  case spec.rewardKind of
    IJ.Coins ->
      case spec.rewardValue of
        Nothing -> do
          logInfo $ "Streak-end Coins reward missing rewardValue journey=" <> journey.id.getId
          pure IJ.AwardSkipped
        Just coinsToAward | coinsToAward <= 0 -> do
          logInfo $ "Streak-end non-positive rewardValue journey=" <> journey.id.getId
          pure IJ.AwardSkipped
        Just coinsToAward -> do
          let entityId = Just campaignKey
          awarded <-
            Coins.awardJourneyMilestoneCoins
              driverId
              merchantId
              merchantOpCityId
              journey.name
              spec.rewardExpirationAt
              coinsToAward
              entityId
              vehCategory
              mbServiceTier
          when (awarded > 0) $ do
            Coins.updateDriverCoins driverId awarded transporterConfig.timeDiffFromUtc
            recordIncentiveJourneyLifetimeEarnings driverId (coinsToRupees transporterConfig awarded)
          logInfo $
            "Awarded "
              <> show awarded
              <> " streak-end coins driver "
              <> driverId.getId
              <> " journey "
              <> journey.name
              <> " campaignKey="
              <> campaignKey
          if awarded > 0 then pure (IJ.Awarded awarded) else pure IJ.AwardSkipped
    IJ.Cash ->
      awardCashOrMgPayout
        driverId
        merchantId
        merchantOpCityId
        transporterConfig
        (streakCashReferenceId driverId campaignKey)
        ("Streak-end journey=" <> journey.id.getId)
        spec
        SLFW.walletReferenceIncentiveBonus
        "Cash"
    IJ.NetOffEarnings ->
      awardCashOrMgPayout
        driverId
        merchantId
        merchantOpCityId
        transporterConfig
        (streakCashReferenceId driverId campaignKey)
        ("Streak-end journey=" <> journey.id.getId)
        spec
        SLFW.walletReferenceMinimumGuaranteeBonus
        "NetOffEarnings"
    IJ.SubscriptionWaiveOff ->
      awardJourneySubscriptionWaiveOff driverId ("streak-end " <> journey.name <> " campaignKey=" <> campaignKey) spec
    IJ.NoReward -> pure (IJ.Awarded 0)
    otherKind -> do
      logInfo $ show otherKind <> " streak-end reward deferred journey=" <> journey.id.getId
      pure IJ.AwardSkipped

-- | Prefer driver-wallet credit when enabled; else create one bank/UPI payout order.
-- Order id / ledger referenceId are the same string so retries cannot double-pay.
-- Awarded = wallet entry or payout order exists. AwardSkipped = neither (no wallet path, no VPA, payout off, partner error).
awardJourneyCashPayout ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Text ->
  Int ->
  Text -> -- wallet ledger referenceType (IncentiveBonus | MinimumGuaranteeBonus)
  m IJ.AwardResult
awardJourneyCashPayout driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees walletRef = do
  let lockKey = "IncentiveJourneyCashLock:" <> referenceId
  locked <- Redis.tryLockRedis lockKey 120
  if not locked
    then do
      alreadyPaid <- hasIncentiveJourneyCashDisbursement referenceId walletRef
      pure $
        if alreadyPaid
          then IJ.Awarded amountRupees
          else IJ.AwardSkipped
    else do
      outcome <- withTryCatch "incentiveJourneyCashPayout" $ awardJourneyCashPayoutLocked driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees walletRef
      void $ Redis.unlockRedis lockKey
      case outcome of
        Right result -> pure result
        Left err -> do
          alreadyPaid <- hasIncentiveJourneyCashDisbursement referenceId walletRef
          if alreadyPaid
            then do
              logInfo $ "Incentive journey cash disbursement already exists referenceId=" <> referenceId <> " driver=" <> driverId.getId
              pure (IJ.Awarded amountRupees)
            else do
              logError $ "Incentive journey cash payout failed referenceId=" <> referenceId <> " driver=" <> driverId.getId <> " error=" <> show err
              pure IJ.AwardSkipped

-- | True when a bank/UPI payout order or the given wallet ledger ref already exists for this referenceId.
hasIncentiveJourneyCashDisbursement ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Finance.HasActorInfo m r) =>
  Text ->
  Text ->
  m Bool
hasIncentiveJourneyCashDisbursement referenceId walletRef = do
  mbOrder <- QPayoutOrder.findByOrderId referenceId
  case mbOrder of
    Just _ -> pure True
    Nothing -> do
      walletEntries <- getEntriesByReference walletRef referenceId
      pure (not (null walletEntries))

-- | Wallet credit when transporter wallet is on and finance_account_config.transferInEnabled.
-- Otherwise False → bank/UPI payout path.
preferIncentiveJourneyWalletCredit ::
  (MonadFlow m, BeamFlow m r) =>
  DTC.TransporterConfig ->
  m Bool
preferIncentiveJourneyWalletCredit transporterConfig = do
  let walletOn = transporterConfig.driverWalletConfig.enableDriverWallet
  if not walletOn
    then pure False
    else do
      driverWalletClass <-
        SLFW.walletClassConfig
          transporterConfig.merchantId.getId
          transporterConfig.merchantOperatingCityId.getId
          DRIVER
      pure driverWalletClass.transferInEnabled

awardJourneyCashPayoutLocked ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Text ->
  Int ->
  Text ->
  m IJ.AwardResult
awardJourneyCashPayoutLocked driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees walletRef = do
  when (amountRupees <= 0) $
    throwError $ InvalidRequest "Incentive journey cash amount is not positive"
  alreadyPaid <- hasIncentiveJourneyCashDisbursement referenceId walletRef
  if alreadyPaid
    then do
      logInfo $ "Incentive journey cash disbursement already exists referenceId=" <> referenceId <> " driver=" <> driverId.getId
      pure (IJ.Awarded amountRupees)
    else do
      preferWallet <- preferIncentiveJourneyWalletCredit transporterConfig
      if preferWallet
        then do
          walletResult <- awardJourneyCashViaWallet driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees walletRef
          case walletResult of
            IJ.Awarded _ -> pure walletResult
            IJ.AwardSkipped -> do
              logInfo $
                "Incentive journey wallet credit skipped; falling back to bank/UPI payout referenceId="
                  <> referenceId
                  <> " driver="
                  <> driverId.getId
              awardJourneyCashViaPayoutOrder driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees
        else awardJourneyCashViaPayoutOrder driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees

-- | Same ledger path as wallet incentives (PlatformAsset → OwnerLiability).
-- Cash → IncentiveBonus; NetOff → MinimumGuaranteeBonus.
awardJourneyCashViaWallet ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Text ->
  Int ->
  Text ->
  m IJ.AwardResult
awardJourneyCashViaWallet driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees walletRef = do
  let amount = fromIntegral amountRupees :: HighPrecMoney
  res <-
    SLFW.createWalletEntryDelta
      DRIVER
      driverId.getId
      amount
      transporterConfig.currency
      merchantId.getId
      merchantOpCityId.getId
      walletRef
      referenceId
      Nothing
  case res of
    Right _ -> do
      recordIncentiveJourneyLifetimeEarnings driverId amount
      logInfo $
        "Credited incentive journey cash to wallet referenceId="
          <> referenceId
          <> " amount="
          <> show amountRupees
          <> " driver="
          <> driverId.getId
      pure (IJ.Awarded amountRupees)
    Left err -> do
      logError $
        "Incentive journey wallet credit failed referenceId="
          <> referenceId
          <> " driver="
          <> driverId.getId
          <> " error="
          <> show err
      pure IJ.AwardSkipped

-- | Legacy Juspay/Stripe/Bulk payout order path (requires verified VPA for Juspay).
awardJourneyCashViaPayoutOrder ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Text ->
  Int ->
  m IJ.AwardResult
awardJourneyCashViaPayoutOrder driverId merchantId merchantOpCityId transporterConfig referenceId amountRupees = do
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  mbVehicle <- QVeh.findById driverId
  let vehicleCategory = fromMaybe DTV.AUTO_CATEGORY ((.category) =<< mbVehicle)
  payoutConfig <-
    getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing}) Nothing
      >>= fromMaybeM (PayoutConfigNotFound (show vehicleCategory) merchantOpCityId.getId)
  unless payoutConfig.isPayoutEnabled $
    throwError $ InvalidRequest "Incentive journey cash payout is not enabled"
  driverInfo <- QDriverInfo.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
  (payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <-
    Payout.getCreatePayoutServiceFlow Payout.MerchantServiceUsageConfigOption DEMSC.PayoutService person.clientSdkVersion merchantOpCityId person.id
  customerVpa <- case payoutServiceFlow of
    IPayout.JuspayFlow ->
      case (driverInfo.payoutVpaStatus, driverInfo.payoutVpa) of
        (Just DI.VIA_WEBHOOK, Just vpa) -> pure (Just vpa)
        (Just DI.VERIFIED_BY_USER, Just vpa) -> pure (Just vpa)
        _ -> throwError $ InvalidRequest "Incentive journey cash payout needs a verified UPI id"
    IPayout.StripeFlow -> pure Nothing
    IPayout.BulkFlow -> pure Nothing
  phoneNo <- mapM decrypt person.mobileNumber
  merchantOperatingCity <- CQMOC.findById (cast merchantOpCityId) >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  let amount = fromIntegral amountRupees :: HighPrecMoney
      createPayoutOrderReq =
        DPayment.mkCreatePayoutServiceReq
          referenceId
          amount
          transporterConfig.currency
          phoneNo
          person.email
          driverId.getId
          payoutConfig.remark
          (Just person.firstName)
          customerVpa
          payoutConfig.orderType
          payoutServiceFlow
          Nothing
          Nothing
      entityName = DPayment.INCENTIVE_JOURNEY_CASHBACK
      createPayoutOrderCall = Payout.createPayoutOrder payoutServiceName merchantOpCityId person.id mbPersonBankAccount
  void $
    DPayment.createPayoutService
      (cast merchantId)
      (Just $ cast merchantOpCityId)
      (cast driverId)
      (Just [referenceId])
      (Just entityName)
      (show merchantOperatingCity.city)
      createPayoutOrderReq
      createPayoutOrderCall
      Nothing
      afterPayoutOrderCreated
  recordIncentiveJourneyLifetimeEarnings driverId amount
  logInfo $
    "Created incentive journey cash payout referenceId="
      <> referenceId
      <> " amount="
      <> show amountRupees
      <> " driver="
      <> driverId.getId
  pure (IJ.Awarded amountRupees)

-- | After a verified UPI id is saved, pay cash milestones from the last 7 days
-- whose target was reached and whose payout never started. Status becomes Completed only when the payout order exists.
retryVerifiedVpaJourneyCashPayouts ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  m ()
retryVerifiedVpaJourneyCashPayouts driverId = do
  outcome <- withTryCatch "IncentiveJourney:retryVerifiedVpaJourneyCashPayouts" $ do
    driverInfo <- QDriverInfo.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
    let vpaVerified =
          isJust driverInfo.payoutVpa
            && driverInfo.payoutVpaStatus `elem` [Just DI.VIA_WEBHOOK, Just DI.VERIFIED_BY_USER]
    when vpaVerified $ do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      transporterConfig <-
        getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
          >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
      now <- getCurrentTime
      let since = addUTCTime (negate $ 7 * 24 * 60 * 60) now
      pending <- QStatsExtra.findAwaitingCashByPersonSince (cast driverId) since
      forM_ pending $ \row -> do
        rowOutcome <-
          withTryCatch "IncentiveJourney:payOneAwaitingCashRow" $
            payOneAwaitingCashRow driverId person.merchantId person.merchantOperatingCityId transporterConfig row
        case rowOutcome of
          Left err ->
            logError $
              "Incentive journey cash backfill row failed driver="
                <> driverId.getId
                <> " statsId="
                <> row.id.getId
                <> " error="
                <> show err
          Right () -> pure ()
  case outcome of
    Left err ->
      logError $
        "Incentive journey cash VPA backfill failed driver="
          <> driverId.getId
          <> " error="
          <> show err
    Right () -> pure ()

payOneAwaitingCashRow ::
  JourneyCashPayoutFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DIJS.IncentiveJourneyStats ->
  m ()
payOneAwaitingCashRow driverId merchantId merchantOpCityId transporterConfig stats = do
  let targetMet =
        evaluateCondition
          (Convert.toLibConditionOperator stats.conditionOperator)
          stats.currentValue
          stats.conditionValue
  case stats.cohortJourneyMappingId of
    Nothing ->
      logInfo $ "Skipping incentive journey cash backfill; cohort journey mapping missing statsId=" <> stats.id.getId
    Just _ | not targetMet || stats.rewardType /= IJCommon.Cash -> pure ()
    Just cjmId -> do
      mbMilestone <- QMilestone.findById stats.milestoneId
      case mbMilestone of
        Just milestone
          | milestone.rewardType == IJCommon.Cash,
            Just amount <- milestone.rewardValue,
            amount > 0 -> do
            let referenceId =
                  "milestone:"
                    <> driverId.getId
                    <> ":"
                    <> cjmId.getId
                    <> ":"
                    <> stats.milestoneId.getId
                    <> ":"
                    <> stats.periodKey
            result <-
              awardJourneyCashPayout
                driverId
                merchantId
                merchantOpCityId
                transporterConfig
                referenceId
                amount
                SLFW.walletReferenceIncentiveBonus
            case result of
              IJ.Awarded _ -> QStatsExtra.markJourneyCashPaid stats.id amount
              IJ.AwardSkipped -> pure ()
        _ ->
          logInfo $ "Skipping incentive journey cash backfill; milestone is not a positive cash reward statsId=" <> stats.id.getId

milestoneCashReferenceId :: Id DP.Person -> IJ.RewardDispatchCtx -> Text
milestoneCashReferenceId driverId ctx =
  "milestone:"
    <> driverId.getId
    <> ":"
    <> ctx.cohortJourneyMappingId
    <> ":"
    <> ctx.milestoneId
    <> ":"
    <> ctx.periodKey

streakCashReferenceId :: Id DP.Person -> Text -> Text
streakCashReferenceId driverId campaignKey =
  "streak:" <> driverId.getId <> ":" <> campaignKey

-- | Applies dashboard subscription waive config. Missing config keeps the previous
-- hardcoded default (100%, 1 day, YATRI_SUBSCRIPTION, WITHOUT_OFFER).
awardJourneySubscriptionWaiveOff ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  Text ->
  IJ.RewardSpec ->
  m IJ.AwardResult
awardJourneySubscriptionWaiveOff driverId contextLabel spec = do
  let waiveOff = fromMaybe defaultSubscriptionWaiveOff spec.subscriptionWaiveOff
  case (readMaybe (T.unpack waiveOff.serviceName), readMaybe (T.unpack waiveOff.waiveOffMode)) of
    (Nothing, _) -> do
      logInfo $ "SubscriptionWaiveOff skipped (invalid serviceName=" <> waiveOff.serviceName <> ") " <> contextLabel
      pure IJ.AwardSkipped
    (_, Nothing) -> do
      logInfo $ "SubscriptionWaiveOff skipped (invalid waiveOffMode=" <> waiveOff.waiveOffMode <> ") " <> contextLabel
      pure IJ.AwardSkipped
    (Just serviceName, Just waiveOfMode) -> do
      mbDriverPlan <- SQPlan.findByDriverIdAndServiceName driverId serviceName
      case mbDriverPlan of
        Nothing -> do
          logInfo $
            "SubscriptionWaiveOff skipped (no driver_plan service="
              <> waiveOff.serviceName
              <> ") "
              <> contextLabel
              <> " driver="
              <> driverId.getId
          pure IJ.AwardSkipped
        Just driverPlan -> do
          SQPlan.updateWaiveOffPercantageAndType
            DDriverPlan.WaiveOffEntity
              { daysValidFor = fromIntegral waiveOff.daysValidFor,
                driverId = driverId.getId,
                percentage = fromIntegral waiveOff.percentage,
                serviceName = serviceName,
                waiveOfMode = waiveOfMode
              }
          mbSavings <- estimateSubscriptionWaiveSavingsRupees driverPlan waiveOff
          forM_ mbSavings $ recordIncentiveJourneyLifetimeEarnings driverId
          logInfo $
            "SubscriptionWaiveOff applied ("
              <> show waiveOff.percentage
              <> "%, daysValidFor="
              <> show waiveOff.daysValidFor
              <> ", service="
              <> waiveOff.serviceName
              <> ", mode="
              <> waiveOff.waiveOffMode
              <> ", estimatedSavings="
              <> show mbSavings
              <> ") "
              <> contextLabel
              <> " driver="
              <> driverId.getId
          pure (IJ.Awarded waiveOff.percentage)

defaultSubscriptionWaiveOff :: IJ.SubscriptionWaiveOffSpec
defaultSubscriptionWaiveOff =
  IJ.SubscriptionWaiveOffSpec
    { percentage = 100,
      daysValidFor = 1,
      serviceName = "YATRI_SUBSCRIPTION",
      waiveOffMode = "WITHOUT_OFFER"
    }

-- | Lifetime IJ ₹ counter on driver_stats (Benefits / performance). Skips <= 0.
recordIncentiveJourneyLifetimeEarnings ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  HighPrecMoney ->
  m ()
recordIncentiveJourneyLifetimeEarnings driverId amount =
  QDriverStatsExtra.incrementTotalIncentiveJourneyEarnings (cast driverId) amount

coinsToRupees :: DTC.TransporterConfig -> Int -> HighPrecMoney
coinsToRupees transporterConfig coins =
  fromIntegral coins * transporterConfig.coinConversionRate

-- | Estimate SWO value as plan fee per day × daysValidFor × percentage/100.
estimateSubscriptionWaiveSavingsRupees ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DDriverPlan.DriverPlan ->
  IJ.SubscriptionWaiveOffSpec ->
  m (Maybe HighPrecMoney)
estimateSubscriptionWaiveSavingsRupees driverPlan waiveOff = do
  mbPlan <- CQP.findByIdAndPaymentModeWithServiceName driverPlan.planId driverPlan.planType driverPlan.serviceName
  pure $ do
    plan <- mbPlan
    let perDay = planBaseAmountPerDay plan.planBaseAmount
        pct = fromIntegral waiveOff.percentage / 100.0
        days = fromIntegral waiveOff.daysValidFor
        savings = perDay * days * pct
    guard (savings > 0)
    Just savings

planBaseAmountPerDay :: PlanBaseAmount -> HighPrecMoney
planBaseAmountPerDay = \case
  DAILY_BASE amount -> amount
  WEEKLY_BASE amount -> amount / 7
  MONTHLY_BASE amount -> amount / 30
  PERRIDE_BASE amount -> amount
  RECHARGE_BASE amount -> amount

-- | Dashboard waive-off for one driver milestone period row.
waiveDriverMilestone ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DIJ.IncentiveJourney ->
  Id DCJM.CohortJourneyMapping ->
  Id DIJM.IncentiveJourneyMilestone ->
  Text ->
  Maybe DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  m ()
waiveDriverMilestone driverId merchantId merchantOpCityId transporterConfig journey cohortJourneyMappingId milestoneId periodKey mbVehCategory mbServiceTier = do
  let vehCategory = fromMaybe DTV.CAR mbVehCategory
      ijHandle =
        IJ.IncentiveJourneyHandle
          { actor = IJ.DriverActor,
            loadJourneysByIds = \_ -> pure [journey],
            loadMilestones = loadJourneyMilestones,
            dispatchReward = \j ctx spec ->
              dispatchDriverReward driverId merchantId merchantOpCityId transporterConfig j vehCategory mbServiceTier ctx spec,
            dispatchStreakEndReward = \j campaignKey spec ->
              dispatchDriverStreakEndReward driverId merchantId merchantOpCityId transporterConfig j vehCategory mbServiceTier campaignKey spec,
            mbOnMilestoneCompleted = Nothing,
            mbOnMgOptInCleared = Nothing,
            buildMetricContext = MetricBag.buildMetricContext,
            mbSettleOnlineMinutesCap = Nothing
          }
  didWaive <-
    IJ.waiveMilestoneForPeriod
      ijHandle
      (cast driverId)
      (cast merchantId)
      (cast merchantOpCityId)
      (T.pack . show <$> mbVehCategory)
      transporterConfig.timeDiffFromUtc
      journey
      cohortJourneyMappingId
      milestoneId
      periodKey
  when didWaive $ do
    milestones <- loadJourneyMilestones journey.id
    whenJust (find (\m -> m.id == milestoneId) milestones) $ \milestone ->
      void $
        withTryCatch "IncentiveJourney:sendMilestoneWaivedOverlay" $
          sendMilestoneWaivedOverlay merchantOpCityId driverId journey milestone milestones

-- | Dashboard: diagnose streak-end / periodDays-slice reward; optionally trigger if ReadyToAward.
-- Scoped stats only (period keys the award path checks). Idempotent on trigger via campaignKey.
inspectOrTriggerStreakEndReward ::
  JourneyRewardDispatchFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DIJ.IncentiveJourney ->
  DCJM.CohortJourneyMapping ->
  Text ->
  Bool ->
  Maybe DTV.VehicleCategory ->
  Maybe DCommon.ServiceTierType ->
  m IJ.StreakEndInspectResult
inspectOrTriggerStreakEndReward driverId merchantId merchantOpCityId transporterConfig journey cjm periodKey trigger mbVehCategory mbServiceTier = do
  let vehCategory = fromMaybe DTV.CAR mbVehCategory
  milestones <- loadJourneyMilestones journey.id
  let dispatchStreak j =
        dispatchDriverStreakEndReward
          driverId
          merchantId
          merchantOpCityId
          transporterConfig
          j
          vehCategory
          mbServiceTier
  IJ.inspectAndMaybeTriggerStreakEnd
    dispatchStreak
    (cast driverId)
    journey
    cjm
    milestones
    periodKey
    trigger
    transporterConfig.timeDiffFromUtc

toLibDeltas :: IncentiveMetrics.RideIncentiveDeltas -> IJ.RideDeltas
toLibDeltas deltas =
  IJ.RideDeltas
    { ridesDelta = deltas.ridesDelta,
      earningsDelta = deltas.earningsDelta,
      netEarningsDelta = deltas.netEarningsDelta,
      parkingChargeDelta = deltas.parkingChargeDelta,
      distanceMetersDelta = deltas.distanceMetersDelta,
      rideTimeSecondsDelta = deltas.rideTimeSecondsDelta
    }
