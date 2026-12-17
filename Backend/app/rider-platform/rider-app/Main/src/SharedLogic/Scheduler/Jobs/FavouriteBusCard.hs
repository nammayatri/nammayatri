{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE TypeApplications #-}

-- | The two scheduler jobs behind a favourite bus card. Each favourite has its own chain:
--
--   * 'favouriteBusCardStartJob' runs at the reminder time. It starts the card, queues the first tick, and queues
--     the next day's start itself.
--   * 'favouriteBusCardTickJob' runs every few seconds while the card is up, updates it, and ends it when the window is over.
--
-- A job whose favourite was deleted or edited finds nothing to do and stops, so there is nothing to cancel.
module SharedLogic.Scheduler.Jobs.FavouriteBusCard
  ( favouriteBusCardStartJob,
    favouriteBusCardTickJob,
  )
where

import qualified Data.Time as Time
import Domain.Action.UI.FavouriteBus (findBusConfig, scheduleStartJob)
import qualified Domain.Types.Person as DP
import Domain.Types.RiderConfig (RiderConfig (..))
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.FavouriteBusCard (CardAttributes, CardState)
import SharedLogic.FavouriteBusCardCompute (buildCardAttributes, computeCardStateCached)
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, alertIfBusArriving, cardWindowSeconds, endCard, remindIfNoCard, startCard, updateCard)
import SharedLogic.FavouriteBusSchedule (mkScheduleKey)
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

defaultTickIntervalSecs :: Int
defaultTickIntervalSecs = 30

tickInterval :: Maybe RiderConfig -> Time.NominalDiffTime
tickInterval mbRiderConfig =
  fromIntegral . fromMaybe defaultTickIntervalSecs $ find (> 0) (mbRiderConfig >>= (.busCardTickIntervalSecs))

-- | Only when the favourite cannot be read: past this the tick stops, as no window is longer.
maxRunSeconds :: Time.NominalDiffTime
maxRunSeconds = 24 * 3600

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
              if oneOff == Just True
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
    (riderConfig, attributes, state) <- cardFor person routeCode stopCode
    mbStartedAt <- startCard riderConfig person fresh attributes state
    whenJust mbStartedAt $ \startedAt -> do
      withTryCatch
        "FavouriteBusCardStart:queueTick"
        ( createJobIn @_ @'FavouriteBusCardTick (Just person.merchantId) (Just person.merchantOperatingCityId) (tickInterval (Just riderConfig)) $
            FavouriteBusCardTickJobData {savedLocationId = row.id, startedAt}
        )
        >>= \case
          Right _ -> pure ()
          Left err -> do
            -- With no tick the card would stay frozen, so end it now.
            logError $ "FAV_BUS_TICK_QUEUE_FAILED ending the card favourite=" <> row.id.getId <> " err=" <> show err
            withTryCatch "FavouriteBusCardStart:endUntickedCard" (QSavedReqLocation.findById row.id >>= mapM_ (endCard person))
              >>= either (\endErr -> logError $ "FAV_BUS_UNTICKED_END_FAILED favourite=" <> row.id.getId <> " err=" <> show endErr) pure
      -- a bus already close when the window opens gets its alert now
      withTryCatch "FavouriteBusCardStart:arrivingAlert" (alertIfBusArriving riderConfig person fresh startedAt attributes state)
        >>= either (\err -> logError $ "FAV_BUS_ARRIVING_ALERT_FAILED favourite=" <> row.id.getId <> " err=" <> show err) pure
  _ -> pure ()

favouriteBusCardTickJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusCardTick -> m ExecutionResult
favouriteBusCardTickJob Job {jobInfo} = do
  let FavouriteBusCardTickJobData {savedLocationId, startedAt} = jobInfo.jobData
  loaded <- withTryCatch "FavouriteBusCardTick:load" $ do
    mbRow <- QSavedReqLocation.findById savedLocationId
    mbPerson <- maybe (pure Nothing) (QPerson.findById . (.riderId)) mbRow
    pure (mbRow, mbPerson)
  case loaded of
    Left err -> do
      logError $ "FAV_BUS_TICK_LOAD_FAILED favourite=" <> savedLocationId.getId <> " err=" <> show err
      now <- getCurrentTime
      pure $
        if Time.diffUTCTime now startedAt >= maxRunSeconds
          then Complete
          else ReSchedule (Time.addUTCTime (tickInterval Nothing) now)
    Right (Just row, mbPerson)
      | sameInstant row.activityStartedAt startedAt -> case mbPerson of
        Nothing -> pure Complete
        Just person -> do
          now <- getCurrentTime
          -- a failed lookup counts as on, so a config read failure never kills the tick chain
          mbRiderConfig <- either (const Nothing) Just <$> withTryCatch "FavouriteBusCardTick:riderConfig" (findRiderConfig person)
          let enabled = maybe True isCardEnabled mbRiderConfig
          if not enabled || Time.diffUTCTime now startedAt >= fromIntegral (cardWindowSeconds row)
            then endCard person row >> pure Complete
            else do
              withTryCatch "FavouriteBusCardTick:updateCard" (updateTodaysCard person row)
                >>= either (\err -> logError $ "FAV_BUS_TICK_FAILED favourite=" <> savedLocationId.getId <> " err=" <> show err) pure
              pure $ ReSchedule (Time.addUTCTime (tickInterval mbRiderConfig) now)
    Right _ -> pure Complete
  where
    -- the run time is stored with the row, so allow for rounding
    sameInstant mbStored started = maybe False (\stored -> abs (Time.diffUTCTime stored started) < 1) mbStored

updateTodaysCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> m ()
updateTodaysCard person row = case (row.routeCode, row.fromStopCode) of
  (Just routeCode, Just stopCode) -> do
    (riderConfig, attributes, state) <- cardFor person routeCode stopCode
    updateCard person row attributes state
    remindIfNoCard riderConfig person row attributes state
    whenJust row.activityStartedAt $ \startedAt -> alertIfBusArriving riderConfig person row startedAt attributes state
  _ -> pure ()

-- | Off by default. The start job still queues the next day, so switching on resumes every favourite.
cardEnabled :: FavouriteBusCardFlow m r => DP.Person -> m Bool
cardEnabled person = isCardEnabled <$> findRiderConfig person

isCardEnabled :: RiderConfig -> Bool
isCardEnabled riderConfig = fromMaybe False riderConfig.favouriteBusCardEnabled

findRiderConfig :: FavouriteBusCardFlow m r => DP.Person -> m RiderConfig
findRiderConfig person =
  getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)

cardFor :: FavouriteBusCardFlow m r => DP.Person -> Text -> Text -> m (RiderConfig, CardAttributes, CardState)
cardFor person routeCode stopCode = do
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  riderConfig <- findRiderConfig person
  attributes <- buildCardAttributes integratedBPPConfig routeCode stopCode
  state <- computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode
  pure (riderConfig, attributes, state)
