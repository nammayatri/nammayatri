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
--   * 'favouriteBusCardTickJob' runs every few seconds while the card is up, updates it, and ends it after an hour.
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
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, cardWindowSeconds, endCard, remindIfNoCard, startCard, updateCard)
import SharedLogic.FavouriteBusSchedule (mkScheduleKey)
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

-- | How often a running card is refreshed.
tickIntervalSeconds :: Time.NominalDiffTime
tickIntervalSeconds = 30

-- | A start that runs later than this after its time (the scheduler was down) is skipped: a card for a bus the rider
-- has probably already caught is worse than none. The next day's start is still queued.
maxLateStartSeconds :: Time.NominalDiffTime
maxLateStartSeconds = 900

favouriteBusCardStartJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusCardStart -> m ExecutionResult
favouriteBusCardStartJob Job {jobInfo} = do
  let FavouriteBusCardStartJobData {savedLocationId, scheduleKey = jobKey, scheduledFor, oneOff} = jobInfo.jobData
  QSavedReqLocation.findById savedLocationId >>= \case
    Nothing -> dropJob "favourite deleted"
    Just row -> case (row.reminderTime, row.recurrenceRuleDays, row.fromStopCode) of
      (Just reminderTime, Just days, Just stopCode)
        | mkScheduleKey reminderTime days stopCode == jobKey ->
          QPerson.findById row.riderId >>= \case
            Nothing -> dropJob "rider deleted"
            Just person -> do
              now <- getCurrentTime
              -- the switch lookup is inside the catch too, so a config read failure only skips today and never loses the chain
              started <- withTryCatch "FavouriteBusCardStart:startCard" $ do
                enabled <- cardEnabled person
                unless enabled $ logInfo $ "FAV_BUS_START_SKIPPED switched off for city " <> person.merchantOperatingCityId.getId
                when (enabled && Time.diffUTCTime now scheduledFor <= maxLateStartSeconds) $
                  startTodaysCard person row now
              either (\err -> logError $ "FAV_BUS_START_FAILED favourite=" <> savedLocationId.getId <> " err=" <> show err) pure started
              -- the next day's start, after the work, so a failure above never loses the chain. A one-off start (after a
              -- stop edit) queues none: the edit already queued the regular chain, and a second would make two.
              unless (oneOff == Just True) $ scheduleStartJob person row.id reminderTime days stopCode
              pure Complete
      _ -> dropJob "favourite edited, a newer start job exists"

dropJob :: (Monad m, Log m) => Text -> m ExecutionResult
dropJob reason = logInfo ("FAV_BUS_START_DROPPED " <> reason) >> pure Complete

startTodaysCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> UTCTime -> m ()
startTodaysCard person row now = case (row.routeCode, row.fromStopCode) of
  (Just routeCode, Just stopCode) -> do
    -- a card left over from an earlier run (its tick chain died) must not block today's start
    fresh <-
      if maybe False (\startedAt -> Time.diffUTCTime now startedAt >= fromIntegral cardWindowSeconds) row.activityStartedAt
        then do
          endCard person row
          fromMaybe row <$> QSavedReqLocation.findById row.id
        else pure row
    (riderConfig, attributes, state) <- cardFor person routeCode stopCode
    startCard riderConfig person fresh attributes state
    after <- QSavedReqLocation.findById row.id
    -- a tick only for a card this run actually started
    case (fresh.activityStartedAt, after >>= (.activityStartedAt)) of
      (Nothing, Just startedAt) ->
        withTryCatch
          "FavouriteBusCardStart:queueTick"
          ( createJobIn @_ @'FavouriteBusCardTick (Just person.merchantId) (Just person.merchantOperatingCityId) tickIntervalSeconds $
              FavouriteBusCardTickJobData {savedLocationId = row.id, startedAt}
          )
          >>= \case
            Right _ -> pure ()
            Left err -> do
              -- no tick would ever refresh or end this card, so end it now rather than leave it frozen for the hour
              logError $ "FAV_BUS_TICK_QUEUE_FAILED ending the card favourite=" <> row.id.getId <> " err=" <> show err
              mapM_ (endCard person) after
      _ -> pure ()
  _ -> pure ()

favouriteBusCardTickJob :: FavouriteBusCardFlow m r => Job 'FavouriteBusCardTick -> m ExecutionResult
favouriteBusCardTickJob Job {jobInfo} = do
  let FavouriteBusCardTickJobData {savedLocationId, startedAt} = jobInfo.jobData
  QSavedReqLocation.findById savedLocationId >>= \case
    Just row
      | sameInstant row.activityStartedAt startedAt ->
        QPerson.findById row.riderId >>= \case
          Nothing -> pure Complete
          Just person -> do
            now <- getCurrentTime
            -- a failed lookup counts as on, so a config read failure never kills the tick chain
            enabled <- either (const True) identity <$> withTryCatch "FavouriteBusCardTick:cardEnabled" (cardEnabled person)
            -- switched off while the card runs: end it now rather than keep updating it
            if not enabled || Time.diffUTCTime now startedAt >= fromIntegral cardWindowSeconds
              then endCard person row >> pure Complete
              else do
                withTryCatch "FavouriteBusCardTick:updateCard" (updateTodaysCard person row)
                  >>= either (\err -> logError $ "FAV_BUS_TICK_FAILED favourite=" <> savedLocationId.getId <> " err=" <> show err) pure
                pure $ ReSchedule (Time.addUTCTime tickIntervalSeconds now)
    -- deleted, edited to another stop, ended by a newer run: this chain is over
    _ -> pure Complete
  where
    -- the run time is stored with the row, so allow for rounding
    sameInstant mbStored started = maybe False (\stored -> abs (Time.diffUTCTime stored started) < 1) mbStored

updateTodaysCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> m ()
updateTodaysCard person row = case (row.routeCode, row.fromStopCode) of
  (Just routeCode, Just stopCode) -> do
    (riderConfig, attributes, state) <- cardFor person routeCode stopCode
    updateCard person row attributes state
    remindIfNoCard riderConfig person row attributes state
  _ -> pure ()

-- | The city's off switch for the card (rider_config favouriteBusCardEnabled). Empty means on. When off, the start job
-- sends nothing but still queues the next day, so switching it back on resumes every favourite.
cardEnabled :: FavouriteBusCardFlow m r => DP.Person -> m Bool
cardEnabled person = do
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  pure $ fromMaybe True riderConfig.favouriteBusCardEnabled

-- | The card for a route and stop right now: its fixed part and what it shows, with the city's config.
cardFor :: FavouriteBusCardFlow m r => DP.Person -> Text -> Text -> m (RiderConfig, CardAttributes, CardState)
cardFor person routeCode stopCode = do
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  attributes <- buildCardAttributes integratedBPPConfig routeCode stopCode
  state <- computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode
  pure (riderConfig, attributes, state)
