module Storage.Queries.SavedReqLocationExtra where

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

-- Favourite buses share this table and must stay out of saved places (findAllByRiderIdAndTag is left unfiltered on purpose).
-- "Not a bus route", because rows cached before the kind column have no kind.
placeOnly :: Se.Clause Postgres BeamSRL.SavedReqLocationT
placeOnly = Se.Is BeamSRL.kind $ Se.Not (Se.Eq (Just BUS_ROUTE))

busRouteOnly :: Se.Clause Postgres BeamSRL.SavedReqLocationT
busRouteOnly = Se.Is BeamSRL.kind $ Se.Eq (Just BUS_ROUTE)

findById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SavedReqLocation -> m (Maybe SavedReqLocation)
findById locId = findOneWithKV [Se.Is BeamSRL.id $ Se.Eq (getId locId)]

findAllBusRouteByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [SavedReqLocation]
findAllBusRouteByRiderId perId = findAllWithOptionsKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), busRouteOnly]] (Se.Desc BeamSRL.createdAt) Nothing Nothing

countBusRouteByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countBusRouteByRiderId perId = findAllWithKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), busRouteOnly]] <&> length

deleteBusRouteByRiderIdAndTag :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m ()
deleteBusRouteByRiderIdAndTag perId favTag = deleteWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq favTag), busRouteOnly]]

updateFavouriteBusDetails :: (MonadFlow m, EsqDBFlow m r) => Id SavedReqLocation -> Text -> Double -> Double -> Text -> [Int] -> Maybe Int -> Bool -> Int -> UTCTime -> m ()
updateFavouriteBusDetails locId stopCode stopLat stopLon reminderTime days windowMins once version now =
  updateWithKV
    [Se.Set BeamSRL.fromStopCode (Just stopCode), Se.Set BeamSRL.lat stopLat, Se.Set BeamSRL.lon stopLon, Se.Set BeamSRL.reminderTime (Just reminderTime), Se.Set BeamSRL.recurrenceRuleDays (Just days), Se.Set BeamSRL.reminderWindowMins windowMins, Se.Set BeamSRL.notifyOnce (Just once), Se.Set BeamSRL.reminderScheduleVersion (Just version), Se.Set BeamSRL.updatedAt now]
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

existsByRiderIdAndTag :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Text -> m Bool
existsByRiderIdAndTag perId addressTag = oneExists [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq addressTag)]]

findAllByRiderIdAndTag :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Text -> m [SavedReqLocation]
findAllByRiderIdAndTag perId addressTag = findAllWithKV [Se.And [Se.Is BeamSRL.riderId (Se.Eq (getId perId)), Se.Is BeamSRL.tag (Se.Eq addressTag)]]

findByLatLonAndRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> LatLong -> m (Maybe SavedReqLocation)
findByLatLonAndRiderId personId LatLong {..} = findOneWithKV [Se.And [Se.Is BeamSRL.lat (Se.Eq lat), Se.Is BeamSRL.lon (Se.Eq lon), Se.Is BeamSRL.riderId (Se.Eq (getId personId)), placeOnly]]

countAllByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countAllByRiderId perId = findAllWithKV [Se.And [Se.Is BeamSRL.riderId $ Se.Eq (getId perId), placeOnly]] <&> length
