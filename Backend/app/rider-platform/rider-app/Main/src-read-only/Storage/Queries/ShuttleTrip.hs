{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.ShuttleTrip where

import qualified Data.Time
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.ShuttleTrip
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.ShuttleTrip as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleTrip.ShuttleTrip -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.ShuttleTrip.ShuttleTrip] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.ShuttleTrip.ShuttleTrip -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findAllByMerchantOperatingCityIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> m [Domain.Types.ShuttleTrip.ShuttleTrip]))
findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCityId serviceDate session = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.serviceDate $ Se.Eq serviceDate,
          Se.Is Beam.session $ Se.Eq session
        ]
    ]

findAllByTripIdAndServiceDate :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Data.Time.Day -> m [Domain.Types.ShuttleTrip.ShuttleTrip])
findAllByTripIdAndServiceDate tripId serviceDate = do findAllWithKV [Se.And [Se.Is Beam.tripId $ Se.Eq tripId, Se.Is Beam.serviceDate $ Se.Eq serviceDate]]

findByPersonIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> m (Maybe Domain.Types.ShuttleTrip.ShuttleTrip)))
findByPersonIdAndServiceDateAndSession personId serviceDate session = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId),
          Se.Is Beam.serviceDate $ Se.Eq serviceDate,
          Se.Is Beam.session $ Se.Eq session
        ]
    ]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.ShuttleTrip.ShuttleTrip -> m (Maybe Domain.Types.ShuttleTrip.ShuttleTrip)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleTrip.ShuttleTrip -> m ()
updateByPrimaryKey (Domain.Types.ShuttleTrip.ShuttleTrip {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.bppRideId bppRideId,
      Se.Set Beam.chosenPlan chosenPlan,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.officeLat officeLat,
      Se.Set Beam.officeLon officeLon,
      Se.Set Beam.officeName officeName,
      Se.Set Beam.officeStopCode officeStopCode,
      Se.Set Beam.officeTime officeTime,
      Se.Set Beam.personId (Kernel.Types.Id.getId personId),
      Se.Set Beam.routeId routeId,
      Se.Set Beam.serviceDate serviceDate,
      Se.Set Beam.session session,
      Se.Set Beam.status status,
      Se.Set Beam.stopCode stopCode,
      Se.Set Beam.stopLat stopLat,
      Se.Set Beam.stopLon stopLon,
      Se.Set Beam.stopName stopName,
      Se.Set Beam.stopTime stopTime,
      Se.Set Beam.timeSlot timeSlot,
      Se.Set Beam.tripId tripId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.ShuttleTrip Domain.Types.ShuttleTrip.ShuttleTrip where
  fromTType' (Beam.ShuttleTripT {..}) = do
    pure $
      Just
        Domain.Types.ShuttleTrip.ShuttleTrip
          { bppRideId = bppRideId,
            chosenPlan = chosenPlan,
            createdAt = createdAt,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            officeLat = officeLat,
            officeLon = officeLon,
            officeName = officeName,
            officeStopCode = officeStopCode,
            officeTime = officeTime,
            personId = Kernel.Types.Id.Id personId,
            routeId = routeId,
            serviceDate = serviceDate,
            session = session,
            status = status,
            stopCode = stopCode,
            stopLat = stopLat,
            stopLon = stopLon,
            stopName = stopName,
            stopTime = stopTime,
            timeSlot = timeSlot,
            tripId = tripId,
            updatedAt = updatedAt
          }

instance ToTType' Beam.ShuttleTrip Domain.Types.ShuttleTrip.ShuttleTrip where
  toTType' (Domain.Types.ShuttleTrip.ShuttleTrip {..}) = do
    Beam.ShuttleTripT
      { Beam.bppRideId = bppRideId,
        Beam.chosenPlan = chosenPlan,
        Beam.createdAt = createdAt,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.officeLat = officeLat,
        Beam.officeLon = officeLon,
        Beam.officeName = officeName,
        Beam.officeStopCode = officeStopCode,
        Beam.officeTime = officeTime,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.routeId = routeId,
        Beam.serviceDate = serviceDate,
        Beam.session = session,
        Beam.status = status,
        Beam.stopCode = stopCode,
        Beam.stopLat = stopLat,
        Beam.stopLon = stopLon,
        Beam.stopName = stopName,
        Beam.stopTime = stopTime,
        Beam.timeSlot = timeSlot,
        Beam.tripId = tripId,
        Beam.updatedAt = updatedAt
      }
