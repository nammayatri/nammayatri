{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The judge job (SharedLogic.BehaviourManagement.Judge): runs the rulebook of every behaviour
-- with an offence (a rider complaint or a low rating) pending for the driver, most severe first,
-- never while the driver is on a ride. No retries and no rescheduling: a driver on a ride is judged at that ride's end.
module SharedLogic.Allocator.Jobs.JudgeBehaviour
  ( judgeBehaviour,
  )
where

import qualified Data.Aeson as A
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverStats as DDS
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorEngine.Types as BET
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Scheduler
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Allocator (AllocatorJobType (..), JudgeBehaviourJobData (..))
import qualified SharedLogic.BehaviourManagement.ConsequenceDispatcher as BehaviorDispatch
import qualified SharedLogic.BehaviourManagement.Judge as Judge
import qualified SharedLogic.BehaviourManagement.Packs as Packs
import qualified SharedLogic.BehaviourManagement.RunRules as RunRules
import SharedLogic.External.LocationTrackingService.Types
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStats as QDriverStats
import Tools.Error
import Tools.Metrics (CoreMetrics)

-- | What happened to one pending behaviour in a run.
data DomainOutcome
  = DomainJudged Int Int -- consequences, communications
  | DomainSkipped
  | DomainNotClaimed
  | DomainFailed

judgeBehaviour ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r,
    CoreMetrics m,
    HasLocationService m r,
    JobCreator r m,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r
  ) =>
  Job 'JudgeBehaviour ->
  m ExecutionResult
judgeBehaviour Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let driverId = jobInfo.jobData.driverId
      merchantOpCityId = jobInfo.jobData.merchantOperatingCityId
  result <- try @_ @SomeException $ runJudge driverId merchantOpCityId
  case result of
    Right () -> pure Complete
    Left err -> do
      -- A behaviour's own failure is caught per behaviour; what lands here stops the run (e.g. a
      -- Redis or DB error). Behaviours already claimed are judged or lost; the ones not yet
      -- claimed stay in the set and the next ride end or offence retriggers the judge.
      logError $ "Judge: run stopped for driver " <> driverId.getId <> ": " <> show err <> "; behaviours not yet claimed stay pending"
      pure $ Terminate ("Judge run stopped: " <> show err <> "; behaviours not yet claimed stay pending")

runJudge ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r,
    CoreMetrics m,
    HasLocationService m r,
    JobCreator r m,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  m ()
runJudge driverId merchantOpCityId = do
  -- Cleared first, so an offence reported during this run can schedule the next one.
  Judge.clearJudgeScheduled driverId
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  if driverInfo.onRide
    then logInfo $ "Judge: driver " <> driverId.getId <> " is on a ride; pending behaviours wait for that ride's end"
    else do
      members <- Judge.readJudgePending driverId
      if null members
        then logInfo $ "Judge: nothing pending for driver " <> driverId.getId <> " (set empty or expired)"
        else judgePending driverId merchantOpCityId members

judgePending ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r,
    CoreMetrics m,
    HasLocationService m r,
    JobCreator r m,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  [Text] ->
  m ()
judgePending driverId merchantOpCityId members = do
  let parsed = map (\member -> (member, readMaybe @LYT.LogicDomain (T.unpack member))) members
      unknown = [member | (member, Nothing) <- parsed]
      notJudged = [(member, domain) | (member, Just domain) <- parsed, domain `notElem` Judge.judgeRunOrder]
      known = [(member, domain) | (member, Just domain) <- parsed, domain `elem` Judge.judgeRunOrder]
  -- A member no domain parses from (e.g. written by a newer build during a rolling deploy) is
  -- dropped so it can't stick in the set; it never stops the others.
  forM_ unknown $ \member -> do
    void $ Judge.claimJudgePending driverId member
    logWarning $ "Judge: removed unknown pending member " <> show member <> " for driver " <> driverId.getId
  -- Only the judge's own behaviours run (cancellation stays inline, with its own cooldown tags);
  -- any other domain is removed the same way and never run.
  forM_ notJudged $ \(member, domain) -> do
    void $ Judge.claimJudgePending driverId member
    logWarning $ "Judge: removed pending " <> show domain <> " for driver " <> driverId.getId <> " because it is not one of the judge's behaviours (judgeRunOrder)"
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let ordered = sortOn (runRank . snd) known
  (outcomes, leftPending) <- judgeInOrder transporterConfig ordered
  let messages = sum [consequences + communications | (_, DomainJudged consequences communications) <- outcomes]
  logInfo $
    "Judge: run for driver " <> driverId.getId <> " judged "
      <> T.intercalate ", " (map (uncurry showOutcome) outcomes)
      <> (if null leftPending then "" else "; left pending for the next ride end: " <> T.intercalate ", " (map show leftPending))
      <> "; consequences + communications this run: "
      <> show messages
  where
    -- Each behaviour first checks that the driver is still free: a ride assigned during the run
    -- stops it, and the behaviours not yet claimed stay in the set for that ride's end (a block
    -- mid-ride would stop the ride's location pings). Check, then claim: nothing to put back.
    judgeInOrder _ [] = pure ([], [])
    judgeInOrder transporterConfig remaining@((member, domain) : rest) = do
      stillFree <- driverStillFree
      if not stillFree
        then do
          logInfo $ "Judge: driver " <> driverId.getId <> " not confirmed free mid-run (on a ride, or the driver read failed: see any error above); " <> show (length remaining) <> " behaviours left for the next ride end"
          pure ([], map snd remaining)
        else do
          claimed <- Judge.claimJudgePending driverId member
          outcome <-
            if claimed
              then judgeDomain transporterConfig driverId merchantOpCityId domain
              else pure DomainNotClaimed
          (outcomes, leftPending) <- judgeInOrder transporterConfig rest
          pure ((domain, outcome) : outcomes, leftPending)
    -- A failed or empty read counts as not free: when in doubt, leave the rest for the next trigger.
    driverStillFree = do
      result <- try @_ @SomeException $ QDI.findById driverId
      case result of
        Right (Just driverInfo) -> pure (not driverInfo.onRide)
        Right Nothing -> do
          logError $ "Judge: driver information not found for driver " <> driverId.getId <> " mid-run; stopping the run"
          pure False
        Left err -> do
          logError $ "Judge: on-ride check failed for driver " <> driverId.getId <> " mid-run; stopping the run: " <> show err
          pure False
    -- Most severe first (every domain left here is in the run order).
    runRank domain = fromMaybe (length Judge.judgeRunOrder) $ lookup domain (zip Judge.judgeRunOrder [0 :: Int ..])
    showOutcome domain = \case
      DomainJudged consequences communications -> show domain <> " (consequences " <> show consequences <> ", communications " <> show communications <> ")"
      DomainSkipped -> show domain <> " (skipped: no events window)"
      DomainNotClaimed -> show domain <> " (not claimed: taken by another run, or a Redis error that leaves it pending)"
      DomainFailed -> show domain <> " (failed, see error above)"

-- | Runs one behaviour's rules and dispatches what they decide. A throw is logged and not retried;
-- the other behaviours still run.
judgeDomain ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r,
    CoreMetrics m,
    HasLocationService m r,
    JobCreator r m,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r
  ) =>
  DTC.TransporterConfig ->
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  LYT.LogicDomain ->
  m DomainOutcome
judgeDomain transporterConfig driverId merchantOpCityId domain = do
  result <- try @_ @SomeException $ case Packs.findEventsSupport domain of
    Nothing -> do
      logInfo $ "Judge: skipped " <> show domain <> " for driver " <> driverId.getId <> " because its pack has no events window (eventsSupport)"
      pure DomainSkipped
    Just eventsSupport -> do
      now <- getCurrentTime
      let counterConfig =
            -- Events-only: the dispatcher reads it only for INCREMENT_COUNTER.
            BTT.CounterConfig {windowSizeDays = 1, counters = [], periods = [], hashTagEntityId = False}
          actionEvent =
            BTT.ActionEvent
              { entityType = BTT.DRIVER,
                entityId = driverId.getId,
                actionType = eventsSupport.windowKeyName,
                merchantOperatingCityId = merchantOpCityId.getId,
                flowContext = A.object [],
                eventData = A.object [],
                timestamp = now
              }
          cooldownTags = Judge.judgeCooldownTags domain
      logInfo $ "Judge: running " <> show domain <> " for driver " <> driverId.getId <> " with cooldown tags " <> show cooldownTags
      entityState <- entityStateFor domain driverId
      localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
      output <- RunRules.runBehaviourRules domain merchantOpCityId localTime counterConfig actionEvent entityState cooldownTags
      let dispatchCtx =
            BehaviorDispatch.DispatchContext
              { merchantId = transporterConfig.merchantId,
                merchantOperatingCityId = merchantOpCityId,
                counterConfig = Just counterConfig,
                actionEvent = Just actionEvent
              }
      dispatchOutcome <- BehaviorDispatch.handleConsequences dispatchCtx driverId output.consequences
      BehaviorDispatch.handleCommunications dispatchCtx driverId dispatchOutcome output.communications
      pure $ DomainJudged (length output.consequences) (length output.communications)
  case result of
    Right outcome -> pure outcome
    Left err -> do
      logError $ "Judge: " <> show domain <> " failed for driver " <> driverId.getId <> " and is not retried: " <> show err
      pure DomainFailed

-- | The driver data a behaviour's rules read as entityState. A behaviour that needs driver data adds
-- its own case here; the others get {}. Keep in step with the control-center catalog's events.facts
-- (src/modules/chitragupta/utils/catalogData.ts): a fact CC offers that is not sent here reads as
-- missing, compares false, and its rung never fires.
entityStateFor ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  LYT.LogicDomain ->
  Id DP.Person ->
  m A.Value
entityStateFor domain driverId = case domain of
  LYT.RATING_BEHAVIOR -> do
    stats :: DDS.DriverStats <-
      QDriverStats.findById driverId
        >>= fromMaybeM (InternalError $ "driver_stats not found for driver " <> driverId.getId)
    let entityState =
          A.object
            [ "lifetimeRating" A..= stats.rating,
              "lifetimeRatingCount" A..= fromMaybe 0 stats.totalRatings
            ]
    logInfo $ "Judge: " <> show domain <> " entity state for driver " <> driverId.getId <> ": " <> decodeUtf8 (A.encode entityState)
    pure entityState
  _ -> pure (A.object [])
