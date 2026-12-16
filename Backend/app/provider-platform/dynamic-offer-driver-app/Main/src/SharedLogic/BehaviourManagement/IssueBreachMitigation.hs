{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | DEPRECATED, do not set. The old extra-fare system (counters, daily/weekly blocks, the arrival
-- warning flag). Extra fare is now counted in its events window and judged by the judge
-- (SharedLogic.BehaviourManagement.Packs, ISSUE_BREACH_BEHAVIOR). Everything here runs only if
-- transporter_config.issue_breach_config is set; it must stay unset in every city. To be removed
-- after the events window is live.
module SharedLogic.BehaviourManagement.IssueBreachMitigation where

import qualified Domain.Types.Common as DriverInfo
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Person as DP
import Domain.Types.ServiceTierType
import Domain.Types.TransporterConfig
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SWC
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Lib.Scheduler.Environment
import Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator
import SharedLogic.BehaviourManagement.IssueBreach
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import SharedLogic.External.LocationTrackingService.Types
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.DriverInformation as QDriverInformation
import Tools.Error
import Tools.Metrics (CoreMetrics)
import Tools.Notifications

mkIssueBreachCounterKey :: IssueBreachType -> Text -> Text
mkIssueBreachCounterKey breachType driverId = "driver-offer:issue-breach:" <> show breachType <> "-counter-dId:" <> driverId

mkCompletedBookingCounterKey :: IssueBreachType -> Text -> Text
mkCompletedBookingCounterKey breachType driverId = "driver-offer:issue-breach:" <> show breachType <> ":completed-booking-counter-dId:" <> driverId

mkNotificationSendKey :: IssueBreachType -> Text -> Text
mkNotificationSendKey breachType driverId = "driver-offer:issue-breach:" <> show breachType <> ":pending-notify-entity:" <> driverId

incrementCompletedBookingCounterForIssueBreach ::
  ( Redis.HedisFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  IssueBreachType ->
  Id DP.Person ->
  Integer ->
  m ()
incrementCompletedBookingCounterForIssueBreach breachType driverId windowSize = Redis.withCrossAppRedis $ SWC.incrementWindowCount (mkCompletedBookingCounterKey breachType driverId.getId) (SWC.SlidingWindowOptions windowSize SWC.Days)

incrementIssueBreachCounter ::
  ( Redis.HedisFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  IssueBreachType ->
  Id DP.Person ->
  Integer ->
  m ()
incrementIssueBreachCounter breachType driverId windowSize = Redis.withCrossAppRedis $ SWC.incrementWindowCount (mkIssueBreachCounterKey breachType driverId.getId) (SWC.SlidingWindowOptions windowSize SWC.Days)

getIssueBreachCount ::
  ( Redis.HedisFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  IssueBreachType ->
  Integer ->
  Id DP.Person ->
  m Integer
getIssueBreachCount breachType windowSize driverId = Redis.withCrossAppRedis $ SWC.getCurrentWindowCount (mkIssueBreachCounterKey breachType driverId.getId) (SWC.SlidingWindowOptions windowSize SWC.Days)

getIssueBreachConfig :: IssueBreachType -> TransporterConfig -> Maybe IssueBreachConfig
getIssueBreachConfig breachType transportConfig =
  find (\issueBreachConfig -> issueBreachConfig.ibIssueBreachType == breachType) (fromMaybe [] (transportConfig.issueBreachConfig))

getIssueBreachCooldownTime :: IssueBreachType -> DI.DriverInformation -> Maybe IssueBreachCooldownTime
getIssueBreachCooldownTime issueType driverInfo = do
  issueBreachCooldownTimes <- driverInfo.issueBreachCooldownTimes
  find (\issueBreachCooldownTime -> issueBreachCooldownTime.ibType == issueType) issueBreachCooldownTimes

updateIssueBreachCooldownTimes :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DI.DriverInformation -> IssueBreachCooldownTime -> m ()
updateIssueBreachCooldownTimes driverInfo cooldownTime = do
  let cooldownTimeType = ibType cooldownTime
      updateCooldownTimes = (fromMaybe [] driverInfo.issueBreachCooldownTimes) & filter (\issueBreachCooldownTime -> ibType issueBreachCooldownTime /= cooldownTimeType) & (cooldownTime :)
  QDriverInformation.updateIssueBreachCooldownTimes (pure updateCooldownTimes) driverInfo.driverId

-- The old extra-fare system is off for good: extra fare is judged by the judge now. With this False the
-- block below never runs, whatever transporter_config.issue_breach_config holds (it soft-blocked a driver in
-- a city that still had it set). The counters it reads are still written. Delete this module's blocking
-- code, and the two callers in Lib/DriverScore.hs, in the clean-up PR.
issueBreachMitigationEnabled :: Bool
issueBreachMitigationEnabled = False

issueBreachMitigation ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, CoreMetrics m, HasLocationService m r, JobCreator r m, HasShortDurationRetryCfg r c, Redis.HedisLTSFlowEnv r) =>
  IssueBreachType ->
  TransporterConfig ->
  DI.DriverInformation ->
  m ()
issueBreachMitigation issueType transporterConfig driverInfo
  | not issueBreachMitigationEnabled =
    when (isJust transporterConfig.issueBreachConfig) $
      logWarning $ "Issue breach " <> show issueType <> " not applied for driver " <> driverInfo.driverId.getId <> ": the old extra-fare system is switched off, but transporter_config.issue_breach_config is set for city " <> transporterConfig.merchantOperatingCityId.getId <> ". Unset it."
  | otherwise = when (isJust transporterConfig.issueBreachConfig && not driverInfo.blocked) $ do
    let issueBreachConfigOfIssueType = getIssueBreachConfig issueType transporterConfig
    whenJust issueBreachConfigOfIssueType $ \config -> do
      -- checking if notification not send and sending if ride finished --
      when (config.ibBlockType == IBSoft && (isJust driverInfo.softBlockStiers) && not driverInfo.onRide) $ do
        let isNotificationPendingKey = mkNotificationSendKey issueType driverInfo.driverId.getId
        mbPendingIssueBreachNotificationEntity <- Redis.get isNotificationPendingKey
        whenJust mbPendingIssueBreachNotificationEntity $ \entity -> do
          let notifyDriverJobTs = secondsToNominalDiffTime (fromIntegral config.ibNotifyInMins) * 60
          JC.createJobIn @_ @'SoftBlockNotifyDriver (Just transporterConfig.merchantId) (Just transporterConfig.merchantOperatingCityId) notifyDriverJobTs $
            SoftBlockNotifyDriverRequestJobData
              { driverId = driverInfo.driverId,
                pendingNotificationRedisKey = isNotificationPendingKey,
                entityData = entity
              }
          Redis.del isNotificationPendingKey
      when ((config.ibBlockType == IBHard && not driverInfo.onRide) || (config.ibBlockType == IBSoft && (isNothing driverInfo.softBlockStiers))) $ do
        now <- getCurrentTime
        let (blockReasonDaily, blockReasonWeekly) = getBlockReasonFlag issueType
        let windowSize = toInteger config.ibCountWindowSizeInDays
        (issueBreachRateDaily, completedBookingCountDaily) <- getIssueBreachCountOfDays 1 windowSize
        (issueBreachRateWeekly, completedBookingCountWeekly) <- getIssueBreachCountOfDays 7 windowSize
        let issueBreachCooldownTime = getIssueBreachCooldownTime issueType driverInfo
            mbCooldDownWeekly = issueBreachCooldownTime >>= (.ibWeeklyCooldownTimeInHours)
            mbCooldDownDaily = issueBreachCooldownTime >>= (.ibDailyCooldownTimeInHours)
        blockedOnWeekly <- tryBlockDriver (config.ibNotifyInMins) (config.ibAllowedServiceTiers) (config.ibBlockType) (config.ibRateThresholdWeekly) (config.ibWeeklyMinRidesforBlocking) issueBreachRateWeekly completedBookingCountWeekly (config.ibWeeklyOffenceSuspensionTimeInHours) mbCooldDownWeekly now blockReasonWeekly
        if blockedOnWeekly
          then do
            let calculatedCooldownTime = addUTCTime (fromIntegral config.ibWeeklyCooldownTimeInHours * 60 * 60) now
                finalWeeklyCooldownTime = calculateFinalCoolDownTime mbCooldDownWeekly calculatedCooldownTime
                finalCooldownTime = IssueBreachCooldownTime {ibWeeklyCooldownTimeInHours = Just finalWeeklyCooldownTime, ibDailyCooldownTimeInHours = mbCooldDownDaily, ibType = issueType}
            updateIssueBreachCooldownTimes driverInfo finalCooldownTime
          else do
            blockedOnDaily <- tryBlockDriver (config.ibNotifyInMins) (config.ibAllowedServiceTiers) (config.ibBlockType) (config.ibRateThresholdDaily) (config.ibDailyMinRidesforBlocking) issueBreachRateDaily completedBookingCountDaily (config.ibDailyOffenceSuspensionTimeInHours) mbCooldDownDaily now blockReasonDaily
            when blockedOnDaily $ do
              let calculatedCooldownTime = addUTCTime (fromIntegral config.ibDailyCooldownTimeInHours * 60 * 60) now
                  dailyFinalCooldownTime = calculateFinalCoolDownTime mbCooldDownDaily calculatedCooldownTime
                  weeklyFinalCooldownTime = calculateFinalCoolDownTime mbCooldDownWeekly calculatedCooldownTime
                  finalCooldownTime = IssueBreachCooldownTime {ibDailyCooldownTimeInHours = Just dailyFinalCooldownTime, ibWeeklyCooldownTimeInHours = Just weeklyFinalCooldownTime, ibType = issueType}
              updateIssueBreachCooldownTimes driverInfo finalCooldownTime
  where
    calculateFinalCoolDownTime :: Maybe UTCTime -> UTCTime -> UTCTime
    calculateFinalCoolDownTime prevCooldownTime calculatedCooldownTime =
      case prevCooldownTime of
        Just prevTime -> max prevTime calculatedCooldownTime
        Nothing -> calculatedCooldownTime

    getIssueBreachCountOfDays period windowSize = do
      ibCount <- fmap (sum . map (fromMaybe 0)) $ Redis.withCrossAppRedis $ SWC.getCurrentWindowValuesUptoLast period (mkIssueBreachCounterKey issueType driverInfo.driverId.getId) (SWC.SlidingWindowOptions windowSize SWC.Days)
      completedBookingCount <- fmap (sum . map (fromMaybe 0)) $ Redis.withCrossAppRedis $ SWC.getCurrentWindowValuesUptoLast period (mkCompletedBookingCounterKey issueType driverInfo.driverId.getId) (SWC.SlidingWindowOptions windowSize SWC.Days)
      let ibRate = (ibCount * 100) `div` max 1 completedBookingCount
      return (ibRate, completedBookingCount)

    tryBlockDriver :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, CoreMetrics m, HasLocationService m r, JobCreator r m, HasShortDurationRetryCfg r c, Redis.HedisLTSFlowEnv r) => Int -> [ServiceTierType] -> IssueBreachBlockType -> Int -> Int -> Int -> Int -> Int -> Maybe UTCTime -> UTCTime -> BlockReasonFlag -> m Bool
    tryBlockDriver ibNotifyInMins allowedSTiers ibBlockType issueBreachRateThreshold minCompletedBookingsRequired ibRate completedBookingCount blockTimeInHours cooldownTime now blockReasonFlag = do
      let rule = ibRate >= issueBreachRateThreshold && completedBookingCount >= minCompletedBookingsRequired
          canApplyBlock = rule && maybe True (<= now) cooldownTime
      when canApplyBlock $ do
        let expiryTime = addUTCTime (fromIntegral blockTimeInHours * 60 * 60) now
        let notifyDriverJobTs = secondsToNominalDiffTime (fromIntegral ibNotifyInMins) * 60
        case ibBlockType of
          IBSoft -> do
            logInfo $ "Soft Blocking driver " <> driverInfo.driverId.getId <> " due to issue breach rate " <> show ibRate <> " and completed booking count " <> show completedBookingCount <> ". Reason: " <> show blockReasonFlag
            -- Rarely dropped: the guard above reads a snapshot, so a longer soft block written since then
            -- wins. Only an applied soft block gets its unblock job and its notification.
            result <- QDriverInformation.setSoftBlock (Just allowedSTiers) expiryTime (Just $ show blockReasonFlag) driverInfo.driverId
            case result of
              QDriverInformation.Dropped -> pure ()
              QDriverInformation.Applied mbEndTime -> do
                now' <- getCurrentTime
                let endTime = fromMaybe expiryTime mbEndTime
                JC.createJobIn @_ @'UnblockSoftBlockedDriver (Just transporterConfig.merchantId) (Just transporterConfig.merchantOperatingCityId) (diffUTCTime endTime now') $
                  UnblockSoftBlockedDriverRequestJobData
                    { driverId = driverInfo.driverId
                    }
                let notificationEntityData =
                      IssueBreachEntityData
                        { ibName = "ISSUE_BREACH_" <> show issueType,
                          blockExpirationTime = endTime,
                          blockedReasonFlag = show blockReasonFlag,
                          blockedSTiers = allowedSTiers
                        }
                let isNotificationPendingKey = mkNotificationSendKey issueType driverInfo.driverId.getId
                if not driverInfo.onRide
                  then do
                    void $
                      JC.createJobIn @_ @'SoftBlockNotifyDriver (Just transporterConfig.merchantId) (Just transporterConfig.merchantOperatingCityId) notifyDriverJobTs $
                        SoftBlockNotifyDriverRequestJobData
                          { driverId = driverInfo.driverId,
                            pendingNotificationRedisKey = isNotificationPendingKey,
                            entityData = notificationEntityData
                          }
                  else do
                    void $ Redis.setExp isNotificationPendingKey notificationEntityData (blockTimeInHours * 60 * 60)
          IBHard -> do
            logInfo $ "Blocking driver " <> driverInfo.driverId.getId <> " due to issue breach rate " <> show ibRate <> " and completed booking count " <> show completedBookingCount <> ". Reason: " <> show blockReasonFlag
            -- Rarely dropped: the guard above (not blocked) reads a snapshot, so a block written since
            -- then can win. The unblock job only for an applied block, at its end time. No LTS location
            -- block: LTS would reject every ping (403) of a driver blocked mid-ride.
            result <-
              SFlags.markBlockFlags (cast driverInfo.driverId) $
                SFlags.Block
                  SFlags.BlockPayload
                    { SFlags.bpReason = Just $ "ISSUE_BREACH_" <> show issueType,
                      SFlags.bpExpiryHours = Just blockTimeInHours,
                      SFlags.bpDashboardUserName = "AUTOMATICALLY_BLOCKED_BY_APP",
                      SFlags.bpMerchantId = transporterConfig.merchantId,
                      SFlags.bpReasonCode = "AUTOMATICALLY_BLOCKED_BY_APP",
                      SFlags.bpMerchantOperatingCityId = transporterConfig.merchantOperatingCityId,
                      SFlags.bpBlockedBy = DTDBT.Application,
                      SFlags.bpActive = Just False,
                      SFlags.bpMode = Just DriverInfo.OFFLINE,
                      SFlags.bpFlag = blockReasonFlag
                    }
            case result of
              QDriverInformation.Dropped -> pure ()
              QDriverInformation.Applied mbEndTime -> do
                now' <- getCurrentTime
                let endTime = fromMaybe expiryTime mbEndTime
                JC.createJobIn @_ @'UnblockDriver (Just transporterConfig.merchantId) (Just transporterConfig.merchantOperatingCityId) (diffUTCTime endTime now') $
                  UnblockDriverRequestJobData
                    { driverId = driverInfo.driverId
                    }
      return canApplyBlock

getBlockReasonFlag :: IssueBreachType -> (BlockReasonFlag, BlockReasonFlag)
getBlockReasonFlag issueType =
  case issueType of
    EXTRA_FARE_MITIGATION -> (ExtraFareDaily, ExtraFareWeekly)
