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

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Time as Time
import Domain.Action.UI.FavouriteBus (defaultMaxWindowMins, findBusConfig, scheduleStartJob)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.RiderConfig (RiderConfig (..))
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.FavouriteBusCard (CardAttributes, CardState)
import SharedLogic.FavouriteBusCardCompute (buildCardAttributes, computeCardStateCached, computeCardStateFrom, routeInputs)
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, SendResult (..), alertLive, cardWindowSeconds, defaultArrivalAlertSecs, defaultMaxArrivalAlerts, defaultSecondPushDelaySecs, endCard, endLive, secondPushLive, startCard, updateLive)
import SharedLogic.FavouriteBusLive.Plan
import SharedLogic.FavouriteBusLive.Store
import SharedLogic.FavouriteBusLive.Types (LiveRider (..), RunState)
import SharedLogic.FavouriteBusSchedule (mkScheduleKey)
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

defaultTickIntervalSecs :: Int
defaultTickIntervalSecs = 30

tickInterval :: Maybe RiderConfig -> Time.NominalDiffTime
tickInterval mbRiderConfig =
  fromIntegral . fromMaybe defaultTickIntervalSecs $ find (> 0) (mbRiderConfig >>= (.busCardTickIntervalSecs))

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
                else withTryCatch "FavouriteBusCardStart:queueNext" (scheduleStartJob person row.id (row.notifyOnce == Just True) reminderTime days stopCode (fromMaybe 0 row.reminderScheduleVersion))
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
    fresh <-
      if maybe False (\startedAt -> Time.diffUTCTime now startedAt >= fromIntegral (cardWindowSeconds row)) row.activityStartedAt
        then do
          endCard person row
          fromMaybe row <$> QSavedReqLocation.findById row.id
        else pure row
    (integratedBPPConfig, riderConfig, attributes, state) <- cardFor person routeCode stopCode
    mbStartedAt <- startCard riderConfig person fresh attributes state
    whenJust mbStartedAt $ \_ -> do
      let integratedBppConfigId = integratedBPPConfig.id
      withTryCatch "FavouriteBusCardStart:goLive" (goLive integratedBppConfigId riderConfig person routeCode row.id) >>= \case
        Right True -> pure ()
        Right False -> endNotLive integratedBppConfigId routeCode "run not found"
        Left err -> endNotLive integratedBppConfigId routeCode (show err)
  _ -> pure ()
  where
    endNotLive integratedBppConfigId routeCode reason = do
      logError $ "FAV_BUS_LIVE_ADD_FAILED ending the card favourite=" <> row.id.getId <> " err=" <> reason
      withTryCatch "FavouriteBusCardStart:endNotLive" (removeLiveRider integratedBppConfigId routeCode row.id >> QSavedReqLocation.findById row.id >>= flip whenJust (endCard person))
        >>= either (\err -> logError $ "FAV_BUS_NOT_LIVE_END_FAILED favourite=" <> row.id.getId <> " err=" <> show err) pure

goLive :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> RiderConfig -> DP.Person -> Text -> Id DSRL.SavedReqLocation -> m Bool
goLive integratedBppConfigId riderConfig person routeCode locId = do
  mbRow <- QSavedReqLocation.findById locId
  case mbRow >>= \row -> row.activityStartedAt >>= \startedAt -> mkLiveRider person row startedAt (cardWindowSeconds row) of
    Nothing -> pure False
    Just rider -> do
      addLiveRider integratedBppConfigId routeCode (60 * fromMaybe defaultMaxWindowMins riderConfig.favouriteBusMaxWindowMins) rider
      ensureRouteTicker integratedBppConfigId riderConfig person routeCode
      pure True

ensureRouteTicker :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> RiderConfig -> DP.Person -> Text -> m ()
ensureRouteTicker integratedBppConfigId riderConfig person routeCode = do
  chainId <- generateGUID
  won <- takeTicker integratedBppConfigId routeCode chainId
  when won $ do
    queued <-
      withTryCatch "FavouriteBusCardStart:queueRouteTick" $
        createJobIn @_ @'FavouriteBusRouteTick (Just person.merchantId) (Just person.merchantOperatingCityId) (tickInterval (Just riderConfig)) $
          FavouriteBusRouteTickJobData {merchantOperatingCityId = person.merchantOperatingCityId, integratedBppConfigId, routeCode, chainId}
    case queued of
      Right _ -> logInfo $ "FAV_BUS_ROUTE_TICKER_STARTED route=" <> routeCode <> " chain=" <> chainId
      Left err -> do
        releaseTicker integratedBppConfigId routeCode chainId
        throwError $ InternalError ("FAV_BUS_ROUTE_TICK_QUEUE_FAILED " <> show err)

-- | Off by default. The start job still queues the next day, so switching on resumes every favourite.
cardEnabled :: FavouriteBusCardFlow m r => DP.Person -> m Bool
cardEnabled person = isCardEnabled <$> findRiderConfig person

isCardEnabled :: RiderConfig -> Bool
isCardEnabled riderConfig = fromMaybe False riderConfig.favouriteBusCardEnabled

findRiderConfig :: FavouriteBusCardFlow m r => DP.Person -> m RiderConfig
findRiderConfig person = riderConfigFor person.merchantOperatingCityId

riderConfigFor :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> m RiderConfig
riderConfigFor cityId =
  getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist cityId.getId)

cardFor :: FavouriteBusCardFlow m r => DP.Person -> Text -> Text -> m (DIBC.IntegratedBPPConfig, RiderConfig, CardAttributes, CardState)
cardFor person routeCode stopCode = do
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  riderConfig <- findRiderConfig person
  attributes <- buildCardAttributes integratedBPPConfig routeCode stopCode
  state <- computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode
  pure (integratedBPPConfig, riderConfig, attributes, state)

favouriteBusRouteTickJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusRouteTick -> m ExecutionResult
favouriteBusRouteTickJob Job {jobInfo, merchantId} = do
  let FavouriteBusRouteTickJobData {merchantOperatingCityId = cityId, integratedBppConfigId, routeCode, chainId} = jobInfo.jobData
  (ticker, lockWon, fields) <- readRoute integratedBppConfigId routeCode chainId
  case tickDecision chainId ticker (length fields) of
    StopDuplicate -> do
      when lockWon $ releaseRouteLock integratedBppConfigId routeCode chainId
      logInfo ("FAV_BUS_ROUTE_TICK_DUPLICATE route=" <> routeCode <> " chain=" <> chainId) >> pure Complete
    GoIdle -> do
      when lockWon $ releaseRouteLock integratedBppConfigId routeCode chainId
      releaseTicker integratedBppConfigId routeCode chainId
      remaining <- bucketSize integratedBppConfigId routeCode
      if remaining == 0
        then logInfo ("FAV_BUS_ROUTE_TICKER_STOPPED route=" <> routeCode <> " chain=" <> chainId) >> pure Complete
        else do
          won <- takeTicker integratedBppConfigId routeCode chainId
          if won then queueNextTick merchantId cityId integratedBppConfigId routeCode chainId Nothing else pure Complete
    Proceed -> do
      renewTicker integratedBppConfigId routeCode chainId
      mbRiderConfig <- either (const Nothing) Just <$> withTryCatch "FavouriteBusRouteTick:riderConfig" (riderConfigFor cityId)
      next <- queueNextTick merchantId cityId integratedBppConfigId routeCode chainId mbRiderConfig
      if lockWon
        then do
          withTryCatch "FavouriteBusRouteTick:round" (runRouteRound cityId integratedBppConfigId routeCode mbRiderConfig fields)
            >>= either (\err -> logError $ "FAV_BUS_ROUTE_TICK_FAILED route=" <> routeCode <> " err=" <> show err) pure
          withTryCatch "FavouriteBusRouteTick:releaseLock" (releaseRouteLock integratedBppConfigId routeCode chainId)
            >>= either (\err -> logError $ "FAV_BUS_ROUTE_LOCK_RELEASE_FAILED route=" <> routeCode <> " err=" <> show err) pure
        else logInfo $ "FAV_BUS_ROUTE_TICK_SKIPPED busy route=" <> routeCode
      pure next

queueNextTick :: FavouriteBusCardFlow m r => Maybe (Id DM.Merchant) -> Id DMOC.MerchantOperatingCity -> Id DIBC.IntegratedBPPConfig -> Text -> Text -> Maybe RiderConfig -> m ExecutionResult
queueNextTick merchantId cityId integratedBppConfigId routeCode chainId mbRiderConfig = do
  let interval = tickInterval mbRiderConfig
  queued <-
    withTryCatch "FavouriteBusRouteTick:queueNext" $
      createJobIn @_ @'FavouriteBusRouteTick merchantId (Just cityId) interval $
        FavouriteBusRouteTickJobData {merchantOperatingCityId = cityId, integratedBppConfigId, routeCode, chainId}
  case queued of
    Right _ -> pure Complete
    Left err -> do
      logError $ "FAV_BUS_ROUTE_TICK_QUEUE_FAILED rescheduling route=" <> routeCode <> " err=" <> show err
      now <- getCurrentTime
      pure $ ReSchedule (Time.addUTCTime interval now)

runRouteRound :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> Id DIBC.IntegratedBPPConfig -> Text -> Maybe RiderConfig -> [(Text, Value)] -> m ()
runRouteRound cityId integratedBppConfigId routeCode mbRiderConfig fields = do
  riderConfig <- maybe (riderConfigFor cityId) pure mbRiderConfig
  now <- getCurrentTime
  let (parsed, orphans) = parseBucket fields
  snaps <- forM parsed $ \snap ->
    withTryCatch "FavouriteBusRouteTick:storedToken" (withStoredToken integratedBppConfigId routeCode now (tickInterval (Just riderConfig)) snap) >>= \case
      Right fresh -> pure fresh
      Left err -> logError ("FAV_BUS_ROUTE_TOKEN_READ_FAILED favourite=" <> snap.rider.reminderId.getId <> " err=" <> show err) >> pure snap
  if not (isCardEnabled riderConfig)
    then do
      mapM_ (endRider routeCode . (.rider)) snaps
      writeRouteResults integratedBppConfigId routeCode now [] [] (map (.rider) snaps) orphans
    else do
      let stops = nub [snap.rider.stopCode | snap <- snaps, now < snap.rider.windowEnd]
      (cards, attributes) <-
        if null stops
          then pure (Map.empty, Map.empty)
          else
            withTryCatch "FavouriteBusRouteTick:fetch" (fetchCards cityId riderConfig routeCode stops) >>= \case
              Right fetched -> pure fetched
              Left err -> logError ("FAV_BUS_ROUTE_FETCH_FAILED route=" <> routeCode <> " err=" <> show err) >> pure (Map.empty, Map.empty)
      let plan = planRoute (planConfigOf riderConfig) now cards snaps
      outcomes <- forM plan.actions $ \action -> runAction riderConfig (Map.lookup action.rider.stopCode attributes) action
      ending <- stillEndingRiders integratedBppConfigId routeCode now (map (.rider) plan.ends)
      mapM_ (endRider routeCode) ending
      writeRouteResults
        integratedBppConfigId
        routeCode
        now
        [(action.rider.reminderId, run) | (action, (_, run)) <- zip plan.actions outcomes]
        (map (.rider) plan.ends)
        [action.rider | (action, (PushTokenDead, _)) <- zip plan.actions outcomes]
        orphans

fetchCards :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> RiderConfig -> Text -> [Text] -> m (Map.Map Text CardState, Map.Map Text CardAttributes)
fetchCards cityId riderConfig routeCode stops = do
  integratedBPPConfig <- findBusConfig cityId
  CQMMB.RouteWithBuses {CQMMB.buses = liveBuses} <- CQMMB.getRoutesBuses routeCode integratedBPPConfig
  inputs <- routeInputs integratedBPPConfig riderConfig routeCode liveBuses
  perStop <- forM stops $ \stop ->
    withTryCatch "FavouriteBusRouteTick:card" ((,) <$> computeCardStateFrom integratedBPPConfig riderConfig inputs stop <*> buildCardAttributes integratedBPPConfig routeCode stop) >>= \case
      Right (card, attrs) -> pure (Just (stop, card, attrs))
      Left err -> logError ("FAV_BUS_ROUTE_CARD_FAILED route=" <> routeCode <> " stop=" <> stop <> " err=" <> show err) >> pure Nothing
  let found = catMaybes perStop
  pure (Map.fromList [(stop, card) | (stop, card, _) <- found], Map.fromList [(stop, attrs) | (stop, _, attrs) <- found])

runAction :: FavouriteBusCardFlow m r => RiderConfig -> Maybe CardAttributes -> RiderAction -> m (SendResult, RunState)
runAction riderConfig mbAttributes action = case mbAttributes of
  Nothing -> pure (PushFailed, action.runState)
  Just attributes -> do
    updateResult <- if action.update then attemptPush "update" action.rider.riderId PushFailed (updateLive attributes action.rider action.card) else pure PushFailed
    arrivingSent <- maybe (pure False) (attemptPush "arriving" action.rider.riderId False . alertLive attributes action.rider action.card) action.arriving
    secondSent <- if action.secondPush then attemptPush "secondPush" action.rider.riderId False (secondPushLive riderConfig attributes action.rider action.card) else pure False
    pure (updateResult, nextRunState action (updateResult == PushSent) arrivingSent secondSent)

attemptPush :: FavouriteBusCardFlow m r => Text -> Id DP.Person -> a -> m a -> m a
attemptPush name riderId fallback push =
  withTryCatch ("FavouriteBusRouteTick:" <> name) push >>= \case
    Right result -> pure result
    Left err -> logError ("FAV_BUS_ROUTE_PUSH_FAILED push=" <> name <> " riderId=" <> riderId.getId <> " err=" <> show err) >> pure fallback

endRider :: FavouriteBusCardFlow m r => Text -> LiveRider -> m ()
endRider routeCode rider =
  withTryCatch "FavouriteBusRouteTick:end" (endLive routeCode rider)
    >>= either (\err -> logError $ "FAV_BUS_ROUTE_END_FAILED riderId=" <> rider.riderId.getId <> " err=" <> show err) pure

withStoredToken :: FavouriteBusCardFlow m r => Id DIBC.IntegratedBPPConfig -> Text -> UTCTime -> Time.NominalDiffTime -> RiderSnap -> m RiderSnap
withStoredToken integratedBppConfigId routeCode now interval snap
  | snap.rider.platform == IOS && isNothing snap.rider.activityToken && Time.diffUTCTime now snap.rider.startedAt < 3 * interval =
    QSavedReqLocation.findById snap.rider.reminderId >>= \case
      Just row
        | row.activityStartedAt == Just snap.rider.startedAt,
          Just token <- row.activityPushToken -> do
          let started = snap.rider.startedAt
          void $ modifyLiveRider integratedBppConfigId routeCode snap.rider.reminderId (\current -> if current.startedAt == started then (current :: LiveRider) {activityToken = Just token} else current)
          pure RiderSnap {rider = (snap.rider :: LiveRider) {activityToken = Just token}, runState = snap.runState}
      _ -> pure snap
  | otherwise = pure snap

planConfigOf :: RiderConfig -> PlanConfig
planConfigOf riderConfig =
  PlanConfig
    { arrivalAlertSecs = toInteger $ fromMaybe defaultArrivalAlertSecs riderConfig.favouriteBusArrivalAlertSecs,
      arrivalAlertMinSecs = toInteger $ fromMaybe 0 riderConfig.favouriteBusArrivalAlertMinSecs,
      maxArrivalAlerts = fromMaybe defaultMaxArrivalAlerts riderConfig.favouriteBusMaxArrivalAlerts,
      secondPushDelaySecs = fromMaybe defaultSecondPushDelaySecs riderConfig.busCardSecondPushDelaySecs
    }
