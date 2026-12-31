{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE TypeApplications #-}

module Domain.Action.UI.FavouriteBus
  ( postFavouriteBus,
    getFavouriteBusList,
    deleteFavouriteBusDelete,
    postFavouriteBusActivityToken,
    favouriteBusTag,
    findBusConfig,
    endLiveCard,
    refreshLiveTokens,
    scheduleStartJob,
    scheduleStartNowJob,
    isValidReminderTime,
    isValidGeoHash,
    defaultMaxFavouriteBusRoutes,
    defaultMaxWindowMins,
  )
where

import API.Types.UI.FavouriteBus
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import Data.Char (digitToInt, isDigit)
import Data.List (nub, sort)
import qualified Data.Text as T
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SavedReqLocation as SavedReqLocation
import Domain.Types.Station (Station (..))
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn, createJobInWithCheck)
import SharedLogic.FavouriteBusCard (sortUniqueTiers, tiersFromStored, tiersToStored)
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, cardWindowSeconds, defaultWindowMins, endCard)
import SharedLogic.FavouriteBusLive.Store (modifyLiveRider, removeLiveRider, withLock)
import SharedLogic.FavouriteBusLive.Types (LiveRider (..), startLockKey, withServiceTiers)
import SharedLogic.FavouriteBusSchedule (isInWindow, isOnceRunOver, mkScheduleKey, nextStartTime)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.JobScheduler (FavouriteBusCardStartJobData (..), RiderJobType (FavouriteBusCardStart))
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

postFavouriteBus :: (Maybe (Id Person.Person), Id DM.Merchant) -> CreateFavouriteBusReq -> Flow APISuccess.APISuccess
postFavouriteBus (mbPersonId, _) req = authedPerson mbPersonId >>= \riderId -> createFavouriteBus riderId req

getFavouriteBusList :: (Maybe (Id Person.Person), Id DM.Merchant) -> Flow FavouriteBusListRes
getFavouriteBusList (mbPersonId, _) = authedPerson mbPersonId >>= getFavouriteBuses

deleteFavouriteBusDelete :: (Maybe (Id Person.Person), Id DM.Merchant) -> Text -> Flow APISuccess.APISuccess
deleteFavouriteBusDelete (mbPersonId, _) routeCode = authedPerson mbPersonId >>= \riderId -> deleteFavouriteBus riderId routeCode

postFavouriteBusActivityToken :: (Maybe (Id Person.Person), Id DM.Merchant) -> Text -> RegisterActivityTokenReq -> Flow APISuccess.APISuccess
postFavouriteBusActivityToken (mbPersonId, _) routeCode req = authedPerson mbPersonId >>= \riderId -> registerActivityToken riderId routeCode req

authedPerson :: MonadFlow m => Maybe (Id Person.Person) -> m (Id Person.Person)
authedPerson = fromMaybeM (PersonNotFound "No person found")

defaultMaxFavouriteBusRoutes :: Int
defaultMaxFavouriteBusRoutes = 5

defaultMaxWindowMins :: Int
defaultMaxWindowMins = 60

maxWindowMinsOf :: DRC.RiderConfig -> Int
maxWindowMinsOf cfg = fromMaybe defaultMaxWindowMins (cfg.favouriteBusConfig >>= (.maxWindowMins))

-- | One row per rider and route: saving the same route again updates it.
favouriteBusTag :: Text -> Text
favouriteBusTag routeCode = "BUS_" <> routeCode

isValidReminderTime :: Text -> Bool
isValidReminderTime t = case T.splitOn ":" t of
  [h, m] -> twoDigits h && twoDigits m && toInt h < 24 && toInt m < 60
  _ -> False
  where
    twoDigits x = T.length x == 2 && T.all isDigit x
    toInt = T.foldl' (\acc c -> acc * 10 + digitToInt c) 0

isValidGeoHash :: Text -> Bool
isValidGeoHash t = not (T.null t) && T.length t <= 12 && T.all (`elem` ("0123456789bcdefghjkmnpqrstuvwxyz" :: String)) t

validateCreateReq :: MonadFlow m => CreateFavouriteBusReq -> m ()
validateCreateReq req = do
  when (T.null (T.strip req.routeCode) || T.null (T.strip req.fromStopCode)) $
    throwError $ InvalidRequest "routeCode and fromStopCode are required"
  when (T.length req.routeCode > 100 || T.length req.fromStopCode > 100) $
    throwError $ InvalidRequest "routeCode or fromStopCode is too long"
  if req.notifyOnce == Just True
    then when (length req.weekDays > 1) $ throwError $ InvalidRequest "A one-time reminder takes at most one weekday"
    else when (null req.weekDays) $ throwError $ InvalidRequest "Select at least one weekday"
  unless (all (\d -> d >= 1 && d <= 7) req.weekDays) $
    throwError $ InvalidRequest "weekDays must be between 1 (Monday) and 7 (Sunday)"
  unless (isValidReminderTime req.reminderTime) $
    throwError $ InvalidRequest "reminderTime must be HH:mm (24 hour)"
  unless (maybe True isValidGeoHash req.riderGeoHash) $
    throwError $ InvalidRequest "riderGeoHash must be a geohash of at most 12 characters"

endLiveCard :: FavouriteBusCardFlow m r => Person.Person -> SavedReqLocation.SavedReqLocation -> m ()
endLiveCard person staleRow =
  withTryCatch "FavouriteBus:endLiveCard:lock" (withLock (startLockKey staleRow.id.getId) ("FAV_BUS_START_LOCK_BUSY favourite=" <> staleRow.id.getId) end)
    >>= either (\err -> logError ("FAV_BUS_END_LOCK_FAILED ending without the lock favourite=" <> staleRow.id.getId <> " err=" <> show err) >> end) pure
  where
    end = do
      row <- fromMaybe staleRow <$> QSavedReqLocation.findById staleRow.id
      when (isJust row.activityStartedAt) $
        whenJust ((,) <$> row.routeCode <*> row.liveShard) $ \(routeCode, shard) ->
          forM_ (nub (maybeToList row.merchantOperatingCityId <> [person.merchantOperatingCityId])) $ \cityId ->
            withTryCatch "FavouriteBus:endLiveCard:remove" (findBusConfig cityId >>= \integratedBPPConfig -> removeLiveRider integratedBPPConfig.id routeCode shard row.id)
              >>= either (\err -> logError $ "FAV_BUS_END_REMOVE_FAILED city=" <> cityId.getId <> " favourite=" <> row.id.getId <> " err=" <> show err) pure
      withTryCatch "FavouriteBus:endLiveCard:endCard" (endCard person row)
        >>= either (\err -> logError $ "FAV_BUS_END_CARD_FAILED favourite=" <> row.id.getId <> " err=" <> show err) pure

refreshLiveTokens :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Person.Person -> Maybe Text -> Maybe Text -> m ()
refreshLiveTokens person mbDeviceToken mbNotificationToken =
  when (changed mbDeviceToken person.deviceToken || changed mbNotificationToken person.notificationToken) $
    withTryCatch "FavouriteBus:refreshLiveTokens" refresh
      >>= either (\err -> logError $ "FAV_BUS_TOKEN_REFRESH_FAILED riderId=" <> person.id.getId <> " err=" <> show err) pure
  where
    changed new old = isJust new && new /= old
    refresh = do
      running <- filter (isJust . (.activityStartedAt)) <$> QSavedReqLocation.findAllBusRouteByRiderId person.id
      unless (null running) $ do
        integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
        forM_ running $ \row ->
          whenJust ((,) <$> row.routeCode <*> row.liveShard) $ \(routeCode, shard) ->
            void $ modifyLiveRider integratedBPPConfig.id routeCode shard row.id (\rider -> (rider :: LiveRider) {deviceToken = mbDeviceToken <|> rider.deviceToken, notificationToken = mbNotificationToken <|> rider.notificationToken})

findBusConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m DIBC.IntegratedBPPConfig
findBusConfig cityId =
  fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe
    =<< SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.MULTIMODAL

-- | Queues the next start. A repeating start queues the following day itself, so call this only on create or schedule
-- change; a notifyOnce start (any day, so today if still ahead, else tomorrow) queues nothing after it.
scheduleStartJob :: FavouriteBusCardFlow m r => UTCTime -> Person.Person -> Id SavedReqLocation.SavedReqLocation -> Bool -> Text -> [Int] -> Text -> Int -> m ()
scheduleStartJob now person locId once reminderTime days stopCode version = do
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  case nextStartTime (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now reminderTime (if once && null days then [1 .. 7] else days) of
    Nothing -> logError $ "FAV_BUS_START_NOT_SCHEDULED no next start for favourite " <> locId.getId
    -- Skip if the same start is already pending, else a retried create would leave two daily chains.
    Just next -> do
      fresh <- getCurrentTime
      createJobInWithCheck @_ @'FavouriteBusCardStart (Just person.merchantId) (Just person.merchantOperatingCityId) (max 0 (diffUTCTime next fresh)) (addUTCTime (-3600) next) (addUTCTime 3600 next) (show FavouriteBusCardStart) (Just 1) $
        FavouriteBusCardStartJobData {savedLocationId = locId, scheduleKey = mkScheduleKey reminderTime days stopCode, scheduledFor = next, oneOff = if once then Just True else Nothing, reminderScheduleVersion = Just version}

-- | One-off start after a stop edit, so today's card shows the new stop. It does not queue tomorrow.
scheduleStartNowJob :: Person.Person -> Id SavedReqLocation.SavedReqLocation -> Text -> [Int] -> Text -> Int -> Flow ()
scheduleStartNowJob person locId reminderTime days stopCode version = do
  now <- getCurrentTime
  createJobIn @_ @'FavouriteBusCardStart (Just person.merchantId) (Just person.merchantOperatingCityId) 5 $
    FavouriteBusCardStartJobData {savedLocationId = locId, scheduleKey = mkScheduleKey reminderTime days stopCode, scheduledFor = now, oneOff = Just True, reminderScheduleVersion = Just version}

createFavouriteBus :: Id Person.Person -> CreateFavouriteBusReq -> Flow APISuccess.APISuccess
createFavouriteBus riderId req = do
  validateCreateReq req
  person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  unless (fromMaybe False (riderConfig.favouriteBusConfig >>= (.cardEnabled))) $
    throwError $ InvalidRequest "Favourite bus reminders are not available in this city"
  whenJust req.reminderWindowMins $ \windowMins ->
    when (windowMins > maxWindowMinsOf riderConfig) $
      throwError $ InvalidRequest $ "reminderWindowMins must be at most " <> show (maxWindowMinsOf riderConfig)
  let tag = favouriteBusTag req.routeCode
      -- Any real bus type is kept, even one the route does not list today.
      tiers = sortUniqueTiers (fromMaybe [] req.serviceTiers)
      once = req.notifyOnce == Just True
  now <- getCurrentTime
  let inWindow = isInWindow (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now req.reminderTime (fromMaybe defaultWindowMins req.reminderWindowMins) once (sort (nub req.weekDays))
      onceStart days = if inWindow then Just now else nextStartTime (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now req.reminderTime (if null days then [1 .. 7] else days)
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  station <- OTPRest.getStationByGtfsIdAndStopCode req.fromStopCode integratedBPPConfig >>= fromMaybeM (InvalidRequest $ "Stop not found: " <> req.fromStopCode)
  (lat, lon) <- case (station.lat, station.lon) of
    (Just la, Just lo) -> pure (la, lo)
    _ -> throwError $ InvalidRequest $ "Stop has no coordinates: " <> req.fromStopCode
  existing <- QSavedReqLocation.findAllByRiderIdAndTag riderId tag
  case filter ((== Just SavedReqLocation.BUS_ROUTE) . (.kind)) existing of
    (row : _) -> do
      -- Saving a finished one-time reminder again brings it back, so it needs a free slot like a new one.
      let finished = not (isActiveReminder riderConfig now row)
      when finished $ checkReminderLimit riderConfig now
      let days = sort (nub req.weekDays)
          -- An edit without the field keeps the saved choice; an empty list clears it. A finished one starts clean.
          newTiers = maybe (if finished then [] else tiersFromStored row.reminderServiceTiers) sortUniqueTiers req.serviceTiers
          oldKey = mkScheduleKey <$> row.reminderTime <*> row.recurrenceRuleDays <*> row.fromStopCode
          stopChanged = row.fromStopCode /= Just req.fromStopCode
          running = maybe False (\startedAt -> diffUTCTime now startedAt < fromIntegral (cardWindowSeconds row)) row.activityStartedAt
          -- A running card cannot move to a new stop or start time, so it is ended and a new one takes its place.
          replaceCard = stopChanged || row.reminderTime /= Just req.reminderTime
          -- Restart only inside the window, so nothing pops up outside it.
          restartCard = replaceCard && running && inWindow
          scheduleChanged = oldKey /= Just (mkScheduleKey req.reminderTime days req.fromStopCode)
          -- A finished one-time reminder is booked again on every save; a running one only when its time or kind changes,
          -- so a stop edit mid-run restarts today's card without also booking tomorrow. A finished one is always booked, even
          -- if its card is not yet cleared.
          bookRun
            | once = finished || not running || row.reminderTime /= Just req.reminderTime || row.notifyOnce /= Just True || row.recurrenceRuleDays /= Just days
            -- A one-time run books nothing after itself, so turning it into a repeating one books afresh.
            | otherwise = scheduleChanged || row.notifyOnce == Just True
          version = fromMaybe 0 row.reminderScheduleVersion + (if bookRun || scheduleChanged then 1 else 0)
          onceDate
            | not once = Nothing
            | bookRun = onceStart days
            | otherwise = row.notifyOnceDate
      -- Queue the jobs BEFORE changing the row: an unused job drops itself, but a changed row with no job never starts.
      let startNow = bookRun && not running && inWindow
      when (bookRun && not (once && inWindow)) $
        scheduleStartJob now person row.id once req.reminderTime days req.fromStopCode version
      when restartCard $ scheduleStartNowJob person row.id req.reminderTime days req.fromStopCode version
      when startNow $ scheduleStartNowJob person row.id req.reminderTime days req.fromStopCode version
      QSavedReqLocation.updateFavouriteBusDetails row.id req.fromStopCode lat lon req.reminderTime days req.reminderWindowMins once onceDate (tiersToStored newTiers) version now
      -- A running card picks up a tier change on its next tick. Re-read: it may have started since the row was loaded.
      when (not replaceCard && tiersFromStored row.reminderServiceTiers /= newTiers) $
        QSavedReqLocation.findById row.id >>= flip whenJust \current ->
          whenJust ((,,) <$> current.routeCode <*> current.liveShard <*> current.activityStartedAt) $ \(routeCode, shard, startedAt) ->
            void $ modifyLiveRider integratedBPPConfig.id routeCode shard row.id (\rider -> if rider.startedAt == startedAt then withServiceTiers newTiers rider else rider)
      -- An edit keeps the first place; a finished reminder saved again is new to the rider, so it takes this one.
      -- With no new place sent, the old one stays.
      whenJust (if finished || isNothing row.riderGeoHash then req.riderGeoHash else Nothing) $ \geoHash ->
        QSavedReqLocation.updateRiderGeoHash row.id geoHash now
      when (running && not replaceCard && row.reminderWindowMins /= req.reminderWindowMins) $
        whenJust ((,,) <$> row.routeCode <*> row.liveShard <*> row.activityStartedAt) $ \(routeCode, shard, startedAt) -> do
          let shiftSecs = 60 * (fromMaybe defaultWindowMins req.reminderWindowMins - fromMaybe defaultWindowMins row.reminderWindowMins)
          void $ modifyLiveRider integratedBPPConfig.id routeCode shard row.id (\rider -> if rider.startedAt == startedAt then (rider :: LiveRider) {windowEnd = addUTCTime (fromIntegral shiftSecs) rider.windowEnd} else rider)
      -- End the replaced card last, so a failed update above leaves it alone.
      when (replaceCard && isJust row.activityStartedAt) $ endLiveCard person row
    [] -> do
      unless (null existing) $ throwError $ InvalidRequest "A saved place already uses this name"
      checkReminderLimit riderConfig now
      locId <- generateGUID
      -- Queued before the insert: if the insert fails, the job finds no row and drops itself.
      unless (once && inWindow) $ scheduleStartJob now person locId once req.reminderTime (sort (nub req.weekDays)) req.fromStopCode 0
      when inWindow $ scheduleStartNowJob person locId req.reminderTime (sort (nub req.weekDays)) req.fromStopCode 0
      QSavedReqLocation.create
        SavedReqLocation.SavedReqLocation
          { id = locId,
            lat = lat,
            lon = lon,
            street = Nothing,
            door = Nothing,
            city = Nothing,
            state = Nothing,
            country = Nothing,
            building = Nothing,
            areaCode = Nothing,
            area = Nothing,
            createdAt = now,
            updatedAt = now,
            tag = tag,
            isMoved = Nothing,
            riderId = riderId,
            placeId = Nothing,
            ward = Nothing,
            locationName = Nothing,
            preferredServiceTierType = Nothing,
            kind = Just SavedReqLocation.BUS_ROUTE,
            routeCode = Just req.routeCode,
            fromStopCode = Just req.fromStopCode,
            reminderTime = Just req.reminderTime,
            recurrenceRuleDays = Just (sort (nub req.weekDays)),
            riderGeoHash = req.riderGeoHash,
            merchantId = Just person.merchantId,
            merchantOperatingCityId = Just person.merchantOperatingCityId,
            activityPushToken = Nothing,
            activityStartedAt = Nothing,
            reminderScheduleVersion = Just 0,
            reminderWindowMins = req.reminderWindowMins,
            notifyOnce = Just once,
            notifyOnceDate = if once then onceStart (sort (nub req.weekDays)) else Nothing,
            liveShard = Nothing,
            reminderServiceTiers = tiersToStored tiers
          }
  return APISuccess.Success
  where
    checkReminderLimit :: DRC.RiderConfig -> UTCTime -> Flow ()
    checkReminderLimit cfg now = do
      rows <- QSavedReqLocation.findAllBusRouteByRiderId riderId
      when (length (filter (isActiveReminder cfg now) rows) >= fromMaybe defaultMaxFavouriteBusRoutes (cfg.favouriteBusConfig >>= (.maxRoutes))) $
        throwError $ InvalidRequest "Favourite bus limit reached"

-- | A one-time reminder that has run stays saved, but is not listed and takes no slot.
isActiveReminder :: DRC.RiderConfig -> UTCTime -> SavedReqLocation.SavedReqLocation -> Bool
isActiveReminder cfg now row = not (row.notifyOnce == Just True && fromMaybe False isRunOver)
  where
    isRunOver = isOnceRunOver (secondsToNominalDiffTime cfg.timeDiffFromUtc) now <$> row.reminderTime <*> pure (fromMaybe defaultWindowMins row.reminderWindowMins) <*> row.notifyOnceDate

getFavouriteBuses :: Id Person.Person -> Flow FavouriteBusListRes
getFavouriteBuses riderId = do
  person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  rows <- runInReplica $ QSavedReqLocation.findAllBusRouteByRiderId riderId
  now <- getCurrentTime
  -- A finished one-time reminder stays saved but is not listed.
  return $ FavouriteBusListRes {list = mapMaybe toEntity (filter (isActiveReminder riderConfig now) rows), maxWindowMins = maxWindowMinsOf riderConfig}
  where
    toEntity :: SavedReqLocation.SavedReqLocation -> Maybe FavouriteBusAPIEntity
    toEntity row = do
      rc <- row.routeCode
      sc <- row.fromStopCode
      rt <- row.reminderTime
      pure FavouriteBusAPIEntity {routeCode = rc, fromStopCode = sc, reminderTime = rt, weekDays = fromMaybe [] row.recurrenceRuleDays, riderGeoHash = row.riderGeoHash, reminderWindowMins = fromMaybe defaultWindowMins row.reminderWindowMins, notifyOnce = row.notifyOnce == Just True, notifyOnceDate = row.notifyOnceDate, serviceTiers = tiersFromStored row.reminderServiceTiers}

validateToken :: MonadFlow m => Text -> m ()
validateToken token =
  when (T.null (T.strip token) || T.length token > 1000) $
    throwError $ InvalidRequest "Invalid token"

-- | Ignored when no card is running, so a late report is harmless.
registerActivityToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person.Person -> Text -> RegisterActivityTokenReq -> m APISuccess.APISuccess
registerActivityToken riderId routeCode req = do
  validateToken req.activityPushToken
  rows <- QSavedReqLocation.findAllByRiderIdAndTag riderId (favouriteBusTag routeCode)
  case filter ((== Just SavedReqLocation.BUS_ROUTE) . (.kind)) rows of
    (row : _) | Just startedAt <- row.activityStartedAt -> do
      now <- getCurrentTime
      QSavedReqLocation.updateActivityPushToken row.id req.activityPushToken now
      whenJust ((,) <$> row.routeCode <*> row.liveShard) $ \(rowRouteCode, shard) -> do
        person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
        integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
        updated <- modifyLiveRider integratedBPPConfig.id rowRouteCode shard row.id (\rider -> if rider.startedAt == startedAt then (rider :: LiveRider) {activityToken = Just req.activityPushToken} else rider)
        unless updated $
          logError $ "FAV_BUS_ACTIVITY_TOKEN_NOT_LIVE favourite=" <> row.id.getId <> " city=" <> person.merchantOperatingCityId.getId
    _ -> logInfo $ "Ignoring activity token for " <> routeCode <> ": no running card"
  return APISuccess.Success

deleteFavouriteBus :: Id Person.Person -> Text -> Flow APISuccess.APISuccess
deleteFavouriteBus riderId routeCode = do
  runningRows <- filter (\row -> row.tag == favouriteBusTag routeCode && isJust row.activityStartedAt) <$> QSavedReqLocation.findAllBusRouteByRiderId riderId
  unless (null runningRows) $ do
    person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
    forM_ runningRows $ endLiveCard person
  void $ QSavedReqLocation.deleteBusRouteByRiderIdAndTag riderId (favouriteBusTag routeCode)
  return APISuccess.Success
