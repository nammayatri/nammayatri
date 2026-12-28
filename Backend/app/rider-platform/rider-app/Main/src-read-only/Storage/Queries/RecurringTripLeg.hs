{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.RecurringTripLeg (module Storage.Queries.RecurringTripLeg, module ReExport) where

import qualified Data.Time
import qualified Data.Time.LocalTime
import qualified Domain.Types.RecurringTrip
import qualified Domain.Types.RecurringTripLeg
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.RecurringTripLeg as Beam
import Storage.Queries.RecurringTripLegExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RecurringTripLeg.RecurringTripLeg -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.RecurringTripLeg.RecurringTripLeg] -> m ()
createMany = traverse_ create

findAllByRecurringTripId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip -> m [Domain.Types.RecurringTripLeg.RecurringTripLeg]
findAllByRecurringTripId recurringTripId = do findAllWithKV [Se.Is Beam.recurringTripId $ Se.Eq (Kernel.Types.Id.getId recurringTripId)]

updateBasePlacementById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg ->
  m ()
updateBasePlacementById baseRouteCode baseTripId baseStopCode id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.baseRouteCode baseRouteCode,
      Se.Set Beam.baseTripId baseTripId,
      Se.Set Beam.baseStopCode baseStopCode,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDepartAtById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Data.Time.LocalTime.TimeOfDay -> Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg -> m ()
updateDepartAtById departAt id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.departAt departAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateOpsPlacementById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg ->
  m ()
updateOpsPlacementById opsRouteCode opsStopCode id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.opsRouteCode opsRouteCode, Se.Set Beam.opsStopCode opsStopCode, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStopById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Double ->
  Kernel.Prelude.Maybe Kernel.Prelude.Double ->
  Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.StopSource ->
  Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg ->
  m ()
updateStopById stopCode stopName stopLat stopLon stopSource id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.stopCode stopCode,
      Se.Set Beam.stopName stopName,
      Se.Set Beam.stopLat stopLat,
      Se.Set Beam.stopLon stopLon,
      Se.Set Beam.stopSource stopSource,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg -> m (Maybe Domain.Types.RecurringTripLeg.RecurringTripLeg)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RecurringTripLeg.RecurringTripLeg -> m ()
updateByPrimaryKey (Domain.Types.RecurringTripLeg.RecurringTripLeg {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.baseRouteCode baseRouteCode,
      Se.Set Beam.baseStopCode baseStopCode,
      Se.Set Beam.baseTripId baseTripId,
      Se.Set Beam.departAt departAt,
      Se.Set Beam.destinationLocationId (Kernel.Types.Id.getId destinationLocationId),
      Se.Set Beam.direction direction,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.opsRouteCode opsRouteCode,
      Se.Set Beam.opsStopCode opsStopCode,
      Se.Set Beam.originLocationId (Kernel.Types.Id.getId originLocationId),
      Se.Set Beam.placeAccuracyMeters placeAccuracyMeters,
      Se.Set Beam.placeSource placeSource,
      Se.Set Beam.recurringTripId (Kernel.Types.Id.getId recurringTripId),
      Se.Set Beam.stopCode stopCode,
      Se.Set Beam.stopLat stopLat,
      Se.Set Beam.stopLon stopLon,
      Se.Set Beam.stopName stopName,
      Se.Set Beam.stopSource stopSource,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
