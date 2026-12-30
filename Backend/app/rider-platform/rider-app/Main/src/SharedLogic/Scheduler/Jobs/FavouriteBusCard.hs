{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE TypeApplications #-}

module SharedLogic.Scheduler.Jobs.FavouriteBusCard
  ( favouriteBusCardStartJob,
    favouriteBusRouteTickJob,
  )
where

import BecknV2.FRFS.Enums (ServiceTierType)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Time as Time
import Domain.Action.UI.FavouriteBus (defaultMaxWindowMins, findBusConfig, scheduleStartJob)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.RiderConfig (RiderConfig (..))
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SavedReqLocation as DSRL
import Domain.Utils (mapConcurrentlyInChunks)
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.FavouriteBusCard (CardAttributes, CardMode, CardState (..), cardKey, chosenTierNames, tiersFromStored)
import SharedLogic.FavouriteBusCardCompute (RouteInputs (tierNames), buildCardAttributes, computeCardStateCached, computeCardStateFrom, fetchRouteInputs, scheduledCandidates)
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, SendResult (..), alertLive, cardWindowSeconds, defaultArrivalAlertSecs, defaultMaxArrivalAlerts, defaultSecondPushDelaySecs, defaultWindowMins, endCard, endLive, modeChangeAlert, secondPushLive, startCard, updateLive)
import SharedLogic.FavouriteBusLive.Plan
import SharedLogic.FavouriteBusLive.Store
import SharedLogic.FavouriteBusLive.Types (CardGroup, LiveRider (..), LiveRoute (..), LiveSettings (..), RunState (..), apnsPriority, cardGroup, defaultTickIntervalSecs, liveSettings, pushBatch, startLockKey)
import SharedLogic.FavouriteBusSchedule (mkScheduleKey, windowSecondsFrom)
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))
import Tools.Metrics.BAPMetrics (addFavBusRouteTickSeconds, incrementFavBusRouteTickCounter)

defaultArrivalAlertGapSecs :: Int
defaultArrivalAlertGapSecs = 300

settingsOf :: Maybe RiderConfig -> LiveSettings
settingsOf mbRiderConfig = liveSettings (mbRiderConfig >>= (.favouriteBusConfig))

tickInterval :: Maybe RiderConfig -> Time.NominalDiffTime
tickInterval mbRiderConfig =
  fromIntegral . fromMaybe defaultTickIntervalSecs $ find (> 0) (mbRiderConfig >>= (.favouriteBusConfig) >>= (.tickIntervalSecs))

-- | A start this late (scheduler was down) is skipped; the next day's is still queued.
maxLateStartSeconds :: Time.NominalDiffTime
maxLateStartSeconds = 900

favouriteBusCardStartJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusCardStart -> m ExecutionResult
favouriteBusCardStartJob Job {jobInfo} = do
  let FavouriteBusCardStartJobData {savedLocationId, scheduleKey = jobKey, scheduledFor, oneOff, reminderScheduleVersion = jobVersion} = jobInfo.jobData
  -- A crash would end the daily chain, so a failed lookup retries.
  loaded <- withTryCatch "FavouriteBusCardStart:load" $ do
    mbRow <- QSavedReqLocation.findById savedLocationId
    mbPerson <- maybe (pure Nothing) (QPerson.findById . (.riderId)) mbRow
    pure (mbRow, mbPerson)
  case loaded of
    Left err -> do
      logError $ "FAV_BUS_START_LOAD_FAILED retrying favourite=" <> savedLocationId.getId <> " err=" <> show err
      pure Retry
    Right (Nothing, _) -> dropJob "favourite deleted"
    Right (Just row, mbPerson) -> case (row.reminderTime, row.recurrenceRuleDays, row.fromStopCode) of
      (Just reminderTime, Just days, Just stopCode)
        -- the version drops a job of an earlier schedule even if a later edit restored its values
        | mkScheduleKey reminderTime days stopCode == jobKey && fromMaybe 0 jobVersion == fromMaybe 0 row.reminderScheduleVersion -> case mbPerson of
          Nothing -> dropJob "rider deleted"
          Just person -> do
            now <- getCurrentTime
            -- Queue tomorrow before today's card, so a retry cannot start the card twice.
            queued <-
              if oneOff == Just True || row.notifyOnce == Just True
                then pure (Right ())
                else withTryCatch "FavouriteBusCardStart:queueNext" (scheduleStartJob now person row.id (row.notifyOnce == Just True) reminderTime days stopCode (fromMaybe 0 row.reminderScheduleVersion))
            case queued of
              Left err -> do
                logError $ "FAV_BUS_NEXT_START_FAILED retrying favourite=" <> savedLocationId.getId <> " err=" <> show err
                pure Retry
              Right () -> do
                started <- withTryCatch "FavouriteBusCardStart:startCard" $ do
                  enabled <- cardEnabled person
                  unless enabled $ logInfo $ "FAV_BUS_START_SKIPPED switched off for city " <> person.merchantOperatingCityId.getId
                  when (enabled && Time.diffUTCTime now scheduledFor <= maxLateStartSeconds) $
                    startTodaysCard person row now
                either (\err -> logError $ "FAV_BUS_START_FAILED favourite=" <> savedLocationId.getId <> " err=" <> show err) pure started
                pure Complete
      _ -> dropJob "favourite edited, a newer start job exists"

dropJob :: (Monad m, Log m) => Text -> m ExecutionResult
dropJob reason = logInfo ("FAV_BUS_START_DROPPED " <> reason) >> pure Complete

startTodaysCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> UTCTime -> m ()
startTodaysCard person row now = case (row.routeCode, row.fromStopCode) of
  (Just routeCode, Just stopCode) -> do
    let tiers = tiersFromStored row.reminderServiceTiers
    (integratedBPPConfig, riderConfig, attributes, built) <- cardFor person routeCode stopCode tiers
    withLock (startLockKey row.id.getId) ("FAV_BUS_START_LOCK_BUSY favourite=" <> row.id.getId) $
      QSavedReqLocation.findById row.id >>= flip whenJust \current ->
        if current.reminderScheduleVersion /= row.reminderScheduleVersion || current.fromStopCode /= row.fromStopCode
          then logInfo ("FAV_BUS_START_DROPPED favourite edited favourite=" <> row.id.getId)
          else do
            fresh <-
              if maybe False (\startedAt -> Time.diffUTCTime now startedAt >= fromIntegral (cardWindowSeconds current)) current.activityStartedAt
                then do
                  whenJust current.liveShard $ \shard -> void $ withTryCatch "FavouriteBusCardStart:removeExpired" (removeLiveRider integratedBPPConfig.id routeCode shard row.id)
                  endCard person current
                  fromMaybe current <$> QSavedReqLocation.findById row.id
                else pure current
            -- The rider may have changed the tiers while the card was being built.
            let currentTiers = tiersFromStored current.reminderServiceTiers
            (state, tierNames) <-
              if currentTiers == tiers
                then pure built
                else computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode currentTiers
            mbStartedAt <- startCard riderConfig person fresh attributes tierNames state
            whenJust mbStartedAt $ \_ -> do
              let integratedBppConfigId = integratedBPPConfig.id
              withTryCatch "FavouriteBusCardStart:goLive" (goLive integratedBppConfigId riderConfig person routeCode row.id state.mode) >>= \case
                Right True -> pure ()
                Right False -> endNotLive integratedBppConfigId routeCode "run not found"
                Left err -> endNotLive integratedBppConfigId routeCode (show err)
  _ -> pure ()
  where
    endNotLive integratedBppConfigId routeCode reason = do
      logError $ "FAV_BUS_LIVE_ADD_FAILED ending the card favourite=" <> row.id.getId <> " err=" <> reason
      withTryCatch "FavouriteBusCardStart:endNotLive" (QSavedReqLocation.findById row.id >>= flip whenJust (\fresh -> whenJust fresh.liveShard (\shard -> removeLiveRider integratedBppConfigId routeCode shard row.id) >> endCard person fresh))
        >>= either (\err -> logError $ "FAV_BUS_NOT_LIVE_END_FAILED favourite=" <> row.id.getId <> " err=" <> show err) pure

goLive :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> RiderConfig -> DP.Person -> Text -> Id DSRL.SavedReqLocation -> CardMode -> m Bool
goLive integratedBppConfigId riderConfig person routeCode locId startMode = do
  mbRow <- QSavedReqLocation.findById locId
  case mbRow >>= \row -> row.activityStartedAt >>= \startedAt -> mkLiveRider person row startedAt (liveWindowSeconds riderConfig row startedAt) startMode of
    Nothing -> pure False
    Just rider -> do
      let maxWindowSecs = 60 * fromMaybe defaultMaxWindowMins (riderConfig.favouriteBusConfig >>= (.maxWindowMins))
      shard <- case mbRow >>= (.liveShard) of
        Just pinned -> pure pinned
        Nothing -> do
          claimed <- claimShard integratedBppConfigId routeCode (riderConfig.favouriteBusConfig >>= (.routeBatchSize)) (riderConfig.favouriteBusConfig >>= (.maxShardsPerRoute)) maxWindowSecs
          getCurrentTime >>= QSavedReqLocation.updateLiveShard locId claimed
          pure claimed
      addLiveRider integratedBppConfigId routeCode shard maxWindowSecs rider
      ensureRouteTicker integratedBppConfigId riderConfig person routeCode shard
      pure True

liveWindowSeconds :: RiderConfig -> DSRL.SavedReqLocation -> UTCTime -> Int
liveWindowSeconds riderConfig row startedAt =
  maybe (cardWindowSeconds row) (\reminderTime -> windowSecondsFrom (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) reminderTime (fromMaybe defaultWindowMins row.reminderWindowMins) startedAt) row.reminderTime

ensureRouteTicker :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> RiderConfig -> DP.Person -> Text -> Int -> m ()
ensureRouteTicker integratedBppConfigId riderConfig person routeCode shard = do
  chainId <- generateGUID
  let settings = settingsOf (Just riderConfig)
      liveRoute = LiveRoute {merchantId = Just person.merchantId, cityId = person.merchantOperatingCityId, integratedBppConfigId, routeCode, shard}
  won <- takeTicker settings.tickerLockSecs integratedBppConfigId routeCode shard chainId
  unless won $ markRouteLive settings.tickerLockSecs liveRoute
  when won $ do
    queued <-
      withTryCatch "FavouriteBusCardStart:queueRouteTick" $
        createJobIn @_ @'FavouriteBusRouteTick (Just person.merchantId) (Just person.merchantOperatingCityId) (tickInterval (Just riderConfig)) $
          FavouriteBusRouteTickJobData {merchantOperatingCityId = person.merchantOperatingCityId, integratedBppConfigId, routeCode, shard, chainId}
    case queued of
      Right _ -> do
        markRouteLive settings.stallAlertSecs liveRoute
        logInfo $ "FAV_BUS_ROUTE_TICKER_STARTED route=" <> routeCode <> " shard=" <> show shard <> " chain=" <> chainId
      Left err -> do
        releaseTicker integratedBppConfigId routeCode shard chainId
        throwError $ InternalError ("FAV_BUS_ROUTE_TICK_QUEUE_FAILED " <> show err)

-- | Off by default. The start job still queues the next day, so switching on resumes every favourite.
cardEnabled :: FavouriteBusCardFlow m r => DP.Person -> m Bool
cardEnabled person = isCardEnabled <$> findRiderConfig person

isCardEnabled :: RiderConfig -> Bool
isCardEnabled riderConfig = fromMaybe False (riderConfig.favouriteBusConfig >>= (.cardEnabled))

findRiderConfig :: FavouriteBusCardFlow m r => DP.Person -> m RiderConfig
findRiderConfig person = riderConfigFor person.merchantOperatingCityId

riderConfigFor :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> m RiderConfig
riderConfigFor cityId =
  getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist cityId.getId)

cardFor :: FavouriteBusCardFlow m r => DP.Person -> Text -> Text -> [ServiceTierType] -> m (DIBC.IntegratedBPPConfig, RiderConfig, CardAttributes, (CardState, [Text]))
cardFor person routeCode stopCode tiers = do
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  riderConfig <- findRiderConfig person
  attributes <- buildCardAttributes integratedBPPConfig routeCode stopCode
  card <- computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode tiers
  pure (integratedBPPConfig, riderConfig, attributes, card)

favouriteBusRouteTickJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusRouteTick -> m ExecutionResult
favouriteBusRouteTickJob Job {jobInfo, merchantId} = do
  let FavouriteBusRouteTickJobData {merchantOperatingCityId = cityId, integratedBppConfigId, routeCode, shard, chainId} = jobInfo.jobData
      syncCount =
        withTryCatch "FavouriteBusRouteTick:syncShardCount" (syncShardCount integratedBppConfigId routeCode shard)
          >>= either (\err -> logError $ "FAV_BUS_SHARD_COUNT_SYNC_FAILED route=" <> routeCode <> " shard=" <> show shard <> " err=" <> show err) pure
  mbRiderConfig <- either (const Nothing) Just <$> withTryCatch "FavouriteBusRouteTick:riderConfig" (riderConfigFor cityId)
  let settings = settingsOf mbRiderConfig
      liveRoute = LiveRoute {merchantId, cityId, integratedBppConfigId, routeCode, shard}
      countTick = incrementFavBusRouteTickCounter cityId.getId routeCode (show shard)
  (ticker, lockWon, fields) <- readRoute settings.routeLockSecs integratedBppConfigId routeCode shard chainId
  case tickDecision chainId ticker (length fields) of
    StopDuplicate -> do
      when lockWon $ releaseRouteLock integratedBppConfigId routeCode shard chainId
      countTick "duplicate"
      logInfo ("FAV_BUS_ROUTE_TICK_DUPLICATE route=" <> routeCode <> " chain=" <> chainId) >> pure Complete
    GoIdle -> do
      when lockWon $ releaseRouteLock integratedBppConfigId routeCode shard chainId
      countTick "idle"
      dropLiveRoute liveRoute
      releaseTicker integratedBppConfigId routeCode shard chainId
      remaining <- bucketSize integratedBppConfigId routeCode shard
      if remaining == 0
        then do
          syncCount
          logInfo ("FAV_BUS_ROUTE_TICKER_STOPPED route=" <> routeCode <> " shard=" <> show shard <> " chain=" <> chainId) >> pure Complete
        else do
          won <- takeTicker settings.tickerLockSecs integratedBppConfigId routeCode shard chainId
          if won then markRouteLive settings.stallAlertSecs liveRoute >> queueNextTick merchantId cityId integratedBppConfigId routeCode shard chainId Nothing else pure Complete
    Proceed -> do
      renewTicker settings.tickerLockSecs integratedBppConfigId routeCode shard chainId
      markRouteLive settings.stallAlertSecs liveRoute
      next <- queueNextTick merchantId cityId integratedBppConfigId routeCode shard chainId mbRiderConfig
      if lockWon
        then do
          countTick "proceed"
          roundStart <- getCurrentTime
          withTryCatch "FavouriteBusRouteTick:round" (runRouteRound cityId integratedBppConfigId routeCode shard mbRiderConfig fields)
            >>= either (\err -> logError $ "FAV_BUS_ROUTE_TICK_FAILED route=" <> routeCode <> " err=" <> show err) pure
          roundSecs <- realToFrac . (`Time.diffUTCTime` roundStart) <$> getCurrentTime
          addFavBusRouteTickSeconds cityId.getId routeCode (show shard) roundSecs
          when (roundSecs > fromIntegral settings.slowTickSecs) $
            logError $ "FAV_BUS_ROUTE_TICK_SLOW route=" <> routeCode <> " shard=" <> show shard <> " secs=" <> show roundSecs
          syncCount
          withTryCatch "FavouriteBusRouteTick:releaseLock" (releaseRouteLock integratedBppConfigId routeCode shard chainId)
            >>= either (\err -> logError $ "FAV_BUS_ROUTE_LOCK_RELEASE_FAILED route=" <> routeCode <> " err=" <> show err) pure
        else countTick "busy" >> logInfo ("FAV_BUS_ROUTE_TICK_SKIPPED busy route=" <> routeCode)
      pure next

queueNextTick :: FavouriteBusCardFlow m r => Maybe (Id DM.Merchant) -> Id DMOC.MerchantOperatingCity -> Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> Maybe RiderConfig -> m ExecutionResult
queueNextTick merchantId cityId integratedBppConfigId routeCode shard chainId mbRiderConfig = do
  let interval = tickInterval mbRiderConfig
  queued <-
    withTryCatch "FavouriteBusRouteTick:queueNext" $
      createJobIn @_ @'FavouriteBusRouteTick merchantId (Just cityId) interval $
        FavouriteBusRouteTickJobData {merchantOperatingCityId = cityId, integratedBppConfigId, routeCode, shard, chainId}
  case queued of
    Right _ -> pure Complete
    Left err -> do
      logError $ "FAV_BUS_ROUTE_TICK_QUEUE_FAILED rescheduling route=" <> routeCode <> " err=" <> show err
      now <- getCurrentTime
      pure $ ReSchedule (Time.addUTCTime interval now)

runRouteRound :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> Id DIBC.IntegratedBPPConfig -> Text -> Int -> Maybe RiderConfig -> [(Text, Value)] -> m ()
runRouteRound cityId integratedBppConfigId routeCode shard mbRiderConfig fields = do
  riderConfig <- maybe (riderConfigFor cityId) pure mbRiderConfig
  now <- getCurrentTime
  let (parsed, orphans) = parseBucket fields
  snaps <- forM parsed $ \snap ->
    withTryCatch "FavouriteBusRouteTick:storedToken" (withStoredToken integratedBppConfigId routeCode shard now (tickInterval (Just riderConfig)) snap) >>= \case
      Right fresh -> pure fresh
      Left err -> logError ("FAV_BUS_ROUTE_TOKEN_READ_FAILED favourite=" <> snap.rider.reminderId.getId <> " err=" <> show err) >> pure snap
  if not (isCardEnabled riderConfig)
    then do
      currentRunRiders integratedBppConfigId routeCode shard (map (.rider) snaps) >>= mapM_ (endRider routeCode)
      writeRouteResults integratedBppConfigId routeCode shard now [] [] (map (.rider) snaps) orphans
    else do
      let groups = nub [cardGroup snap.rider | snap <- snaps, now < snap.rider.windowEnd]
          noCards = (Map.empty, Map.empty, [])
      (cards, attributes, tierNames) <-
        if null groups
          then pure noCards
          else
            withTryCatch "FavouriteBusRouteTick:fetch" (fetchCards cityId riderConfig routeCode groups) >>= \case
              Right fetched -> pure fetched
              Left err -> logError ("FAV_BUS_ROUTE_FETCH_FAILED route=" <> routeCode <> " err=" <> show err) >> pure noCards
      let plan = planRoute (planConfigOf riderConfig) now cards snaps
      outcomes <- mapConcurrentlyInChunks (fromMaybe pushBatch (find (> 0) (riderConfig.favouriteBusConfig >>= (.pushConcurrency)))) "FavouriteBusRouteTick:runAction" (\action -> runAction riderConfig routeCode (Map.lookup action.rider.stopCode attributes) (chosenTierNames tierNames (snd (cardGroup action.rider))) action) plan.actions
      ending <- stillEndingRiders integratedBppConfigId routeCode shard now (map (.rider) plan.ends)
      mapM_ (endRider routeCode) ending
      writeRouteResults
        integratedBppConfigId
        routeCode
        shard
        now
        [(action.rider.reminderId, run) | (action, (_, run)) <- zip plan.actions outcomes]
        (map (.rider) plan.ends)
        [action.rider | (action, (PushTokenDead, _)) <- zip plan.actions outcomes]
        orphans

fetchCards :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> RiderConfig -> Text -> [CardGroup] -> m (Map.Map CardGroup CardState, Map.Map Text CardAttributes, [(ServiceTierType, Text)])
fetchCards cityId riderConfig routeCode groups = do
  integratedBPPConfig <- findBusConfig cityId
  inputs <- fetchRouteInputs integratedBPPConfig riderConfig routeCode
  -- The timetable is read at most once a round, and only if some card has no live bus.
  timetable <- liftIO $ newIORef Nothing
  let loadScheduled =
        liftIO (readIORef timetable) >>= \case
          Just trips -> pure trips
          Nothing -> do
            trips <- scheduledCandidates integratedBPPConfig routeCode inputs.tierNames
            liftIO $ writeIORef timetable (Just trips)
            pure trips
  perGroup <- forM groups $ \group@(stop, tiers) ->
    withTryCatch "FavouriteBusRouteTick:card" ((,) <$> computeCardStateFrom integratedBPPConfig riderConfig inputs loadScheduled stop tiers <*> buildCardAttributes integratedBPPConfig routeCode stop) >>= \case
      Right (card, attrs) -> pure (Just (group, card, attrs))
      Left err -> logError ("FAV_BUS_ROUTE_CARD_FAILED route=" <> routeCode <> " stop=" <> stop <> " err=" <> show err) >> pure Nothing
  let found = catMaybes perGroup
  pure (Map.fromList [(group, card) | (group, card, _) <- found], Map.fromList [(stop, attrs) | ((stop, _), _, attrs) <- found], inputs.tierNames)

runAction :: FavouriteBusCardFlow m r => RiderConfig -> Text -> Maybe CardAttributes -> [Text] -> RiderAction -> m (SendResult, RunState)
runAction riderConfig routeCode mbAttributes tierNames action = case mbAttributes of
  Nothing -> pure (PushFailed, action.runState)
  Just attributes -> do
    let settings = settingsOf (Just riderConfig)
    updateResult <-
      if action.update
        then do
          result <- attemptPush "update" action.rider.riderId PushFailed $ do
            mbAlert <- if action.modeAlert then modeChangeAlert riderConfig attributes tierNames action.rider action.card else pure Nothing
            updateLive settings.staleAfterSecs action.priority mbAlert attributes tierNames action.rider action.card
          logInfo $
            "FAV_BUS_CARD_UPDATE_SENT riderId=" <> action.rider.riderId.getId <> " route=" <> routeCode
              <> " priority="
              <> apnsPriority action.priority
              <> " result="
              <> show result
              <> " key="
              <> cardKey action.card
          pure result
        else pure PushFailed
    arrivingSent <- maybe (pure False) (attemptPush "arriving" action.rider.riderId False . alertLive attributes action.rider) action.arriving
    secondSent <- if action.secondPush then attemptPush "secondPush" action.rider.riderId False (secondPushLive riderConfig attributes tierNames action.rider action.card) else pure False
    now <- getCurrentTime
    pure (updateResult, nextRunState now action (updateResult == PushSent) arrivingSent secondSent)

attemptPush :: FavouriteBusCardFlow m r => Text -> Id DP.Person -> a -> m a -> m a
attemptPush name riderId fallback push =
  withTryCatch ("FavouriteBusRouteTick:" <> name) push >>= \case
    Right result -> pure result
    Left err -> logError ("FAV_BUS_ROUTE_PUSH_FAILED push=" <> name <> " riderId=" <> riderId.getId <> " err=" <> show err) >> pure fallback

endRider :: FavouriteBusCardFlow m r => Text -> LiveRider -> m ()
endRider routeCode rider =
  withTryCatch "FavouriteBusRouteTick:end" (endLive routeCode rider)
    >>= either (\err -> logError $ "FAV_BUS_ROUTE_END_FAILED riderId=" <> rider.riderId.getId <> " err=" <> show err) pure

withStoredToken :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> Text -> Int -> UTCTime -> Time.NominalDiffTime -> RiderSnap -> m RiderSnap
withStoredToken integratedBppConfigId routeCode shard now interval snap
  | snap.rider.platform == IOS && isNothing snap.rider.activityToken && Time.diffUTCTime now snap.rider.startedAt < 3 * interval =
    QSavedReqLocation.findById snap.rider.reminderId >>= \case
      Just row
        | row.activityStartedAt == Just snap.rider.startedAt,
          Just token <- row.activityPushToken -> do
          let started = snap.rider.startedAt
          void $ modifyLiveRider integratedBppConfigId routeCode shard snap.rider.reminderId (\current -> if current.startedAt == started then (current :: LiveRider) {activityToken = Just token} else current)
          pure RiderSnap {rider = (snap.rider :: LiveRider) {activityToken = Just token}, runState = snap.runState}
      _ -> pure snap
  | otherwise = pure snap

planConfigOf :: RiderConfig -> PlanConfig
planConfigOf riderConfig =
  PlanConfig
    { arrivalAlertSecs = toInteger $ fromMaybe defaultArrivalAlertSecs (riderConfig.favouriteBusConfig >>= (.arrivalAlertSecs)),
      arrivalAlertMinSecs = toInteger $ fromMaybe 0 (riderConfig.favouriteBusConfig >>= (.arrivalAlertMinSecs)),
      maxArrivalAlerts = fromMaybe defaultMaxArrivalAlerts (riderConfig.favouriteBusConfig >>= (.maxArrivalAlerts)),
      arrivalAlertGapSecs = fromMaybe defaultArrivalAlertGapSecs (riderConfig.favouriteBusConfig >>= (.arrivalAlertGapSecs)),
      secondPushDelaySecs = fromMaybe defaultSecondPushDelaySecs (riderConfig.favouriteBusConfig >>= (.secondPushDelaySecs)),
      urgentEtaSecs = toInteger settings.urgentEtaSecs,
      highPriorityEverySecs = settings.highPriorityEverySecs
    }
  where
    settings = settingsOf (Just riderConfig)
