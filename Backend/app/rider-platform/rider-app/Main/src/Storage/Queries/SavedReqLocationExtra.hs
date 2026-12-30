module Storage.Queries.SavedReqLocationExtra where

import BecknV2.FRFS.Enums (ServiceTierType)
import Database.Beam.Postgres (Postgres)
import Domain.Types.Person (Person)
import Domain.Types.SavedReqLocation
import Kernel.Beam.Functions
import Kernel.External.Maps
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.SavedReqLocation as BeamSRL
import Storage.Queries.OrphanInstances.SavedReqLocation ()

-- Extra code goes here --

placeOnly :: Se.Clause Postgres BeamSRL.SavedReqLocationT
placeOnly = Se.Or [Se.Is BeamSRL.kind $ Se.Eq (Just PLACE), Se.Is BeamSRL.kind $ Se.Eq Nothing]

busRouteOnly :: Se.Clause Postgres BeamSRL.SavedReqLocationT
busRouteOnly = Se.Is BeamSRL.kind $ Se.Eq (Just BUS_ROUTE)

favouriteBusOnly :: Se.Clause Postgres BeamSRL.SavedReqLocationT
favouriteBusOnly = Se.Is BeamSRL.kind $ Se.Eq (Just FAVOURITE_BUS)

findById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SavedReqLocation -> m (Maybe SavedReqLocation)
findById locId = findOneWithKV [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

findAllBusRouteByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [SavedReqLocation]
findAllBusRouteByRiderId perId = findAllWithOptionsKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), busRouteOnly]] (Se.Desc BeamSRL.createdAt) Nothing Nothing

countBusRouteByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countBusRouteByRiderId perId = findAllWithKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), busRouteOnly]] <&> length

deleteBusRouteByRiderIdAndTag :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m ()
deleteBusRouteByRiderIdAndTag perId favTag = deleteWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq favTag), busRouteOnly]]

findAllFavouriteBusByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [SavedReqLocation]
findAllFavouriteBusByRiderId perId = findAllWithOptionsKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), favouriteBusOnly]] (Se.Desc BeamSRL.createdAt) Nothing Nothing

countFavouriteBusByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countFavouriteBusByRiderId perId = findAllWithKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), favouriteBusOnly]] <&> length

deleteFavouriteBusByRiderIdAndTag :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m ()
deleteFavouriteBusByRiderIdAndTag perId favTag = deleteWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq favTag), favouriteBusOnly]]

updateFromStopCode :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Text -> Double -> Double -> UTCTime -> m ()
updateFromStopCode locId stopCode stopLat stopLon now =
  updateWithKV
    [Se.Set BeamSRL.fromStopCode (Just stopCode), Se.Set BeamSRL.lat stopLat, Se.Set BeamSRL.lon stopLon, Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

updateFavouriteBusDetails :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Text -> Double -> Double -> Text -> [Int] -> Maybe Int -> Bool -> Maybe UTCTime -> Maybe [ServiceTierType] -> Int -> UTCTime -> m ()
updateFavouriteBusDetails locId stopCode stopLat stopLon reminderTime days windowMins once onceDate serviceTiers version now =
  updateWithKV
    [Se.Set BeamSRL.fromStopCode (Just stopCode), Se.Set BeamSRL.lat stopLat, Se.Set BeamSRL.lon stopLon, Se.Set BeamSRL.reminderTime (Just reminderTime), Se.Set BeamSRL.recurrenceRuleDays (Just days), Se.Set BeamSRL.reminderWindowMins windowMins, Se.Set BeamSRL.notifyOnce (Just once), Se.Set BeamSRL.notifyOnceDate onceDate, Se.Set BeamSRL.reminderServiceTiers serviceTiers, Se.Set BeamSRL.reminderScheduleVersion (Just version), Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

updateRiderGeoHash :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Text -> UTCTime -> m ()
updateRiderGeoHash locId geoHash now =
  updateWithKV
    [Se.Set BeamSRL.riderGeoHash (Just geoHash), Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

updateActivityState :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Maybe Text -> Maybe UTCTime -> UTCTime -> m ()
updateActivityState locId token startedAt now =
  updateWithKV
    [Se.Set BeamSRL.activityPushToken token, Se.Set BeamSRL.activityStartedAt startedAt, Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

-- | Clears only the given run, so a late end never wipes a newer one.
clearActivityStateIfRun :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> UTCTime -> UTCTime -> m ()
clearActivityStateIfRun locId runStartedAt now =
  updateWithKV
    [Se.Set BeamSRL.activityPushToken Nothing, Se.Set BeamSRL.activityStartedAt Nothing, Se.Set BeamSRL.liveShard Nothing, Se.Set BeamSRL.updatedAt now]
    [Se.And [Se.Is BeamSRL.id $ Se.Eq (getId locId), Se.Is BeamSRL.activityStartedAt $ Se.Eq (Just runStartedAt)]]

updateLiveShard :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Int -> UTCTime -> m ()
updateLiveShard locId shard now =
  updateWithKV
    [Se.Set BeamSRL.liveShard (Just shard), Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

updateActivityPushToken :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Text -> UTCTime -> m ()
updateActivityPushToken locId token now =
  updateWithKV
    [Se.Set BeamSRL.activityPushToken (Just token), Se.Set BeamSRL.updatedAt now]
    [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

findAllByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [SavedReqLocation]
findAllByRiderId perId = findAllWithOptionsKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), placeOnly]] (Se.Desc BeamSRL.updatedAt) Nothing Nothing

deleteByRiderIdAndTag :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m ()
deleteByRiderIdAndTag perId addressTag = deleteWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq addressTag), placeOnly]]

findAllByRiderIdAndTag :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Text -> m [SavedReqLocation]
findAllByRiderIdAndTag perId addressTag = findAllWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq addressTag)]]

findByLatLonAndRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> LatLong -> m (Maybe SavedReqLocation)
findByLatLonAndRiderId personId LatLong {..} = findOneWithKV [Se.And [Se.Is BeamSRL.lat (Se.Eq lat), Se.Is BeamSRL.lon (Se.Eq lon), Se.Is BeamSRL.riderId (Se.Eq (getId personId)), placeOnly]]

countAllByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countAllByRiderId perId = findAllWithKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), placeOnly]] <&> length
