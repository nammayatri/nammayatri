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
  ( CreateFavouriteBusReq (..),
    RegisterActivityTokenReq (..),
    RegisterPushToStartTokenReq (..),
    FavouriteBusAPIEntity (..),
    FavouriteBusListRes (..),
    createFavouriteBus,
    getFavouriteBuses,
    deleteFavouriteBus,
    registerActivityToken,
    registerPushToStartToken,
    favouriteBusTag,
    findBusConfig,
    scheduleStartJob,
    scheduleStartNowJob,
    isValidReminderTime,
    isValidGeoHash,
    defaultMaxFavouriteBusRoutes,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import Data.Char (digitToInt, isDigit)
import Data.List (nub, sort)
import qualified Data.Text as T
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SavedReqLocation as SavedReqLocation
import Domain.Types.Station (Station (..))
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow, cardWindowSeconds, endCard)
import SharedLogic.FavouriteBusSchedule (isDayChosen, mkScheduleKey, nextStartTime)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.JobScheduler (FavouriteBusCardStartJobData (..), RiderJobType (FavouriteBusCardStart))
import qualified SharedLogic.SharedCab.WalkUp as SharedCab
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

-- | What the app sends when a rider favourites a bus route. The person, merchant and city come from the rider.
data CreateFavouriteBusReq = CreateFavouriteBusReq
  { routeCode :: Text,
    fromStopCode :: Text,
    -- | 24 hour "HH:mm" in IST.
    reminderTime :: Text,
    -- | ISO weekdays, 1 = Monday ... 7 = Sunday.
    weekDays :: [Int],
    -- | Geohash of where the rider was when they set the reminder. The app sends it at length 8 and compares it at a
    -- coarser length to show the reminder on the home screen only near that place. Nothing when the location was off.
    riderGeoHash :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data FavouriteBusAPIEntity = FavouriteBusAPIEntity
  { routeCode :: Text,
    fromStopCode :: Text,
    reminderTime :: Text,
    weekDays :: [Int],
    riderGeoHash :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

newtype FavouriteBusListRes = FavouriteBusListRes
  { list :: [FavouriteBusAPIEntity]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | The per-card token iOS gives the running Live Activity. It is new for every card, every day.
newtype RegisterActivityTokenReq = RegisterActivityTokenReq
  { activityPushToken :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | The per-device token iOS gives so the backend can start a card while the app is closed.
newtype RegisterPushToStartTokenReq = RegisterPushToStartTokenReq
  { pushToStartToken :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | Used when the city's rider_config does not set maxFavouriteBusRoutes.
defaultMaxFavouriteBusRoutes :: Int
defaultMaxFavouriteBusRoutes = 5

-- | One row per rider and route. The tag is the identity; saving the same route again replaces the stop, time and days.
favouriteBusTag :: Text -> Text
favouriteBusTag routeCode = "BUS_" <> routeCode

-- | "HH:mm", 00:00 to 23:59, two digits each.
isValidReminderTime :: Text -> Bool
isValidReminderTime t = case T.splitOn ":" t of
  [h, m] -> twoDigits h && twoDigits m && toInt h < 24 && toInt m < 60
  _ -> False
  where
    twoDigits x = T.length x == 2 && T.all isDigit x
    toInt = T.foldl' (\acc c -> acc * 10 + digitToInt c) 0

-- | A geohash: 1 to 12 characters of the geohash alphabet (digits and lower case letters except a, i, l, o).
isValidGeoHash :: Text -> Bool
isValidGeoHash t = not (T.null t) && T.length t <= 12 && T.all (`elem` ("0123456789bcdefghjkmnpqrstuvwxyz" :: String)) t

validateCreateReq :: MonadFlow m => CreateFavouriteBusReq -> m ()
validateCreateReq req = do
  when (T.null (T.strip req.routeCode) || T.null (T.strip req.fromStopCode)) $
    throwError $ InvalidRequest "routeCode and fromStopCode are required"
  when (T.length req.routeCode > 100 || T.length req.fromStopCode > 100) $
    throwError $ InvalidRequest "routeCode or fromStopCode is too long"
  when (null req.weekDays) $ throwError $ InvalidRequest "Select at least one weekday"
  unless (all (\d -> d >= 1 && d <= 7) req.weekDays) $
    throwError $ InvalidRequest "weekDays must be between 1 (Monday) and 7 (Sunday)"
  unless (isValidReminderTime req.reminderTime) $
    throwError $ InvalidRequest "reminderTime must be HH:mm (24 hour)"
  unless (maybe True isValidGeoHash req.riderGeoHash) $
    throwError $ InvalidRequest "riderGeoHash must be a geohash of at most 12 characters"

-- | The city's bus data config, the same lookup FRFSTicketService and MultimodalConfirm use.
findBusConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m DIBC.IntegratedBPPConfig
findBusConfig cityId =
  fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe . SharedCab.withoutCabRows (.agencyKey)
    =<< SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.MULTIMODAL

-- | Queues the favourite's next card start at its reminder time (the city's local time, on the chosen weekdays). The start
-- job makes the following day's start itself, so this is only needed when the favourite is created or its schedule changes.
scheduleStartJob :: FavouriteBusCardFlow m r => Person.Person -> Id SavedReqLocation.SavedReqLocation -> Text -> [Int] -> Text -> m ()
scheduleStartJob person locId reminderTime days stopCode = do
  now <- getCurrentTime
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  case nextStartTime (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now reminderTime days of
    Nothing -> logError $ "FAV_BUS_START_NOT_SCHEDULED no next start for favourite " <> locId.getId
    Just next ->
      createJobIn @_ @'FavouriteBusCardStart (Just person.merchantId) (Just person.merchantOperatingCityId) (diffUTCTime next now) $
        FavouriteBusCardStartJobData {savedLocationId = locId, scheduleKey = mkScheduleKey reminderTime days stopCode, scheduledFor = next, oneOff = Nothing}

-- | After a stop edit ended the running card, starts the card for the new stop a few seconds later (after the same request has
-- updated the row and ended the old card), if today is still one of
-- the chosen days. It is a one-off: it does not queue tomorrow's start, because the edit already queued the regular chain.
scheduleStartNowJob :: Person.Person -> Id SavedReqLocation.SavedReqLocation -> Text -> [Int] -> Text -> Flow ()
scheduleStartNowJob person locId reminderTime days stopCode = do
  now <- getCurrentTime
  riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  when (isDayChosen (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now days) $
    createJobIn @_ @'FavouriteBusCardStart (Just person.merchantId) (Just person.merchantOperatingCityId) 5 $
      FavouriteBusCardStartJobData {savedLocationId = locId, scheduleKey = mkScheduleKey reminderTime days stopCode, scheduledFor = now, oneOff = Just True}

-- | Saving a route the rider already favourited updates that favourite (stop, time, days) instead of adding a second one.
createFavouriteBus :: Id Person.Person -> CreateFavouriteBusReq -> Flow APISuccess.APISuccess
createFavouriteBus riderId req = do
  validateCreateReq req
  person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  let tag = favouriteBusTag req.routeCode
  now <- getCurrentTime
  integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
  station <- OTPRest.getStationByGtfsIdAndStopCode req.fromStopCode integratedBPPConfig >>= fromMaybeM (InvalidRequest $ "Stop not found: " <> req.fromStopCode)
  (lat, lon) <- case (station.lat, station.lon) of
    (Just la, Just lo) -> pure (la, lo)
    _ -> throwError $ InvalidRequest $ "Stop has no coordinates: " <> req.fromStopCode
  existing <- QSavedReqLocation.findAllByRiderIdAndTag riderId tag
  case filter ((== Just SavedReqLocation.BUS_ROUTE) . (.kind)) existing of
    (row : _) -> do
      let days = sort (nub req.weekDays)
          oldKey = mkScheduleKey <$> row.reminderTime <*> row.recurrenceRuleDays <*> row.fromStopCode
          stopChanged = row.fromStopCode /= Just req.fromStopCode
          -- A new card for the new stop is started only if the old card is still inside its hour. A run state left over
          -- from an earlier day (its tick chain died) is only cleared, so no card pops up outside the rider's window.
          restartCard = stopChanged && maybe False (\startedAt -> diffUTCTime now startedAt < fromIntegral cardWindowSeconds) row.activityStartedAt
      -- The jobs are queued BEFORE the row is changed. A job whose row never changed just drops itself, but a changed row
      -- with no job would never start: saving the same values again queues nothing (the key is already the new one).
      -- Only a changed time, days or stop needs a new start job (the old one drops itself); saving the same thing again
      -- must not start a second chain.
      when (oldKey /= Just (mkScheduleKey req.reminderTime days req.fromStopCode)) $
        scheduleStartJob person row.id req.reminderTime days req.fromStopCode
      when restartCard $ scheduleStartNowJob person row.id req.reminderTime days req.fromStopCode
      QSavedReqLocation.updateFavouriteBusDetails row.id req.fromStopCode lat lon req.reminderTime days now
      -- An edit keeps the place the reminder was first set; only a reminder that has none yet takes this one.
      whenJust (if isNothing row.riderGeoHash then req.riderGeoHash else Nothing) $ \geoHash ->
        QSavedReqLocation.updateRiderGeoHash row.id geoHash now
      -- A running card shows the old stop's buses. End it (on iOS and Android) and clear the run state, last, so a failed
      -- update above leaves the rider's card alone and a retry works.
      when (stopChanged && isJust row.activityStartedAt) $ endCard person row
    [] -> do
      -- A place with this tag would block the insert; places cannot be created with a BUS_ tag, so this only guards bad data.
      unless (null existing) $ throwError $ InvalidRequest "A saved place already uses this name"
      riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
      existingCount <- QSavedReqLocation.countBusRouteByRiderId riderId
      when (existingCount >= maxAllowed riderConfig) $
        throwError $ InvalidRequest "Favourite bus limit reached"
      locId <- generateGUID
      -- Queued before the insert: if the insert then fails, the job finds no row and drops itself, and a retry queues again.
      scheduleStartJob person locId req.reminderTime (sort (nub req.weekDays)) req.fromStopCode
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
            activityStartedAt = Nothing
          }
  return APISuccess.Success
  where
    maxAllowed :: DRC.RiderConfig -> Int
    maxAllowed cfg = fromMaybe defaultMaxFavouriteBusRoutes cfg.maxFavouriteBusRoutes

getFavouriteBuses :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id Person.Person -> m FavouriteBusListRes
getFavouriteBuses riderId = do
  rows <- runInReplica $ QSavedReqLocation.findAllBusRouteByRiderId riderId
  return $ FavouriteBusListRes (mapMaybe toEntity rows)
  where
    toEntity :: SavedReqLocation.SavedReqLocation -> Maybe FavouriteBusAPIEntity
    toEntity row = do
      rc <- row.routeCode
      sc <- row.fromStopCode
      rt <- row.reminderTime
      pure FavouriteBusAPIEntity {routeCode = rc, fromStopCode = sc, reminderTime = rt, weekDays = fromMaybe [] row.recurrenceRuleDays, riderGeoHash = row.riderGeoHash}

validateToken :: MonadFlow m => Text -> m ()
validateToken token =
  when (T.null (T.strip token) || T.length token > 1000) $
    throwError $ InvalidRequest "Invalid token"

-- | Saves the running card's token on the favourite. Does nothing when the favourite is gone or no card is running,
-- so a late report after the card ended or the favourite was deleted is harmless.
registerActivityToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person.Person -> Text -> RegisterActivityTokenReq -> m APISuccess.APISuccess
registerActivityToken riderId routeCode req = do
  validateToken req.activityPushToken
  rows <- QSavedReqLocation.findAllByRiderIdAndTag riderId (favouriteBusTag routeCode)
  case filter ((== Just SavedReqLocation.BUS_ROUTE) . (.kind)) rows of
    (row : _) | isJust row.activityStartedAt -> do
      now <- getCurrentTime
      QSavedReqLocation.updateActivityPushToken row.id req.activityPushToken now
    _ -> logInfo $ "Ignoring activity token for " <> routeCode <> ": no running card"
  return APISuccess.Success

-- | Replaces the rider's push-to-start token. The app sends it on every launch. An empty token clears it: the app sends
-- that when the rider turns Live Activities off, because iOS then drops a remote start silently. Without a token the
-- backend sends the rider reminder pushes instead.
registerPushToStartToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person.Person -> RegisterPushToStartTokenReq -> m APISuccess.APISuccess
registerPushToStartToken riderId req = do
  if T.null (T.strip req.pushToStartToken)
    then QPerson.updateBusEtaPushToStartToken Nothing riderId
    else do
      validateToken req.pushToStartToken
      QPerson.updateBusEtaPushToStartToken (Just req.pushToStartToken) riderId
  return APISuccess.Success

-- | Idempotent: removing a favourite that is already gone still succeeds.
deleteFavouriteBus :: Id Person.Person -> Text -> Flow APISuccess.APISuccess
deleteFavouriteBus riderId routeCode = do
  -- A card that is running would otherwise stay on the phone until its end time (iOS) or timeout (Android).
  runningRows <- filter (\row -> row.tag == favouriteBusTag routeCode && isJust row.activityStartedAt) <$> QSavedReqLocation.findAllBusRouteByRiderId riderId
  unless (null runningRows) $ do
    person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
    forM_ runningRows $ endCard person
  void $ QSavedReqLocation.deleteBusRouteByRiderIdAndTag riderId (favouriteBusTag routeCode)
  return APISuccess.Success
