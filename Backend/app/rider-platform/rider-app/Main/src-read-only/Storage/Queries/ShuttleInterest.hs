{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.ShuttleInterest where

import qualified Data.Text
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.Person
import qualified Domain.Types.ShuttleInterest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.ShuttleInterest as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleInterest.ShuttleInterest -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.ShuttleInterest.ShuttleInterest] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.ShuttleInterest.ShuttleInterest]
findAllByMerchantOperatingCityId limit offset merchantOperatingCityId = do findAllWithOptionsKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)] (Se.Desc Beam.updatedAt) limit offset

findAllByMerchantOperatingCityIdAndPassOrganizationId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization ->
  m [Domain.Types.ShuttleInterest.ShuttleInterest]
findAllByMerchantOperatingCityIdAndPassOrganizationId limit offset merchantOperatingCityId passOrganizationId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.passOrganizationId $ Se.Eq (Kernel.Types.Id.getId passOrganizationId)
        ]
    ]
    (Se.Desc Beam.updatedAt)
    limit
    offset

updateBaseByPersonId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateBaseByPersonId morningRouteId morningTripId morningStopCode eveningRouteId eveningTripId eveningStopCode personId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.morningRouteId morningRouteId,
      Se.Set Beam.morningTripId morningTripId,
      Se.Set Beam.morningStopCode morningStopCode,
      Se.Set Beam.eveningRouteId eveningRouteId,
      Se.Set Beam.eveningTripId eveningTripId,
      Se.Set Beam.eveningStopCode eveningStopCode,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]

updateOpsPlaceByPersonId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateOpsPlaceByPersonId morningOpsRouteId morningOpsStopCode eveningOpsRouteId eveningOpsStopCode personId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.morningOpsRouteId morningOpsRouteId,
      Se.Set Beam.morningOpsStopCode morningOpsStopCode,
      Se.Set Beam.eveningOpsRouteId eveningOpsRouteId,
      Se.Set Beam.eveningOpsStopCode eveningOpsStopCode,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.ShuttleInterest.ShuttleInterest)
findByPrimaryKey personId = do findOneWithKV [Se.And [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleInterest.ShuttleInterest -> m ()
updateByPrimaryKey (Domain.Types.ShuttleInterest.ShuttleInterest {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.companyDomain companyDomain,
      Se.Set Beam.daysOfWeek (map show daysOfWeek),
      Se.Set Beam.dropAccuracyMeters dropAccuracyMeters,
      Se.Set Beam.dropAddress dropAddress,
      Se.Set Beam.dropLat dropLat,
      Se.Set Beam.dropLocationSource dropLocationSource,
      Se.Set Beam.dropLon dropLon,
      Se.Set Beam.dropTime dropTime,
      Se.Set Beam.eveningOpsRouteId eveningOpsRouteId,
      Se.Set Beam.eveningOpsStopCode eveningOpsStopCode,
      Se.Set Beam.eveningRouteId eveningRouteId,
      Se.Set Beam.eveningStopCode eveningStopCode,
      Se.Set Beam.eveningTripId eveningTripId,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.morningOpsRouteId morningOpsRouteId,
      Se.Set Beam.morningOpsStopCode morningOpsStopCode,
      Se.Set Beam.morningRouteId morningRouteId,
      Se.Set Beam.morningStopCode morningStopCode,
      Se.Set Beam.morningTripId morningTripId,
      Se.Set Beam.passOrganizationId (Kernel.Types.Id.getId passOrganizationId),
      Se.Set Beam.pausedFrom pausedFrom,
      Se.Set Beam.pausedUntil pausedUntil,
      Se.Set Beam.pickupAccuracyMeters pickupAccuracyMeters,
      Se.Set Beam.pickupAddress pickupAddress,
      Se.Set Beam.pickupLat pickupLat,
      Se.Set Beam.pickupLocationSource pickupLocationSource,
      Se.Set Beam.pickupLon pickupLon,
      Se.Set Beam.pickupTime pickupTime,
      Se.Set Beam.previousForm previousForm,
      Se.Set Beam.startDate startDate,
      Se.Set Beam.stopCode stopCode,
      Se.Set Beam.stopLat stopLat,
      Se.Set Beam.stopLon stopLon,
      Se.Set Beam.stopName stopName,
      Se.Set Beam.stopRequestType stopRequestType,
      Se.Set Beam.stopReviewNote stopReviewNote,
      Se.Set Beam.stopReviewedAt stopReviewedAt,
      Se.Set Beam.stopStatus stopStatus,
      Se.Set Beam.tripType tripType,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehiclePreference vehiclePreference
    ]
    [Se.And [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]]

instance FromTType' Beam.ShuttleInterest Domain.Types.ShuttleInterest.ShuttleInterest where
  fromTType' (Beam.ShuttleInterestT {..}) = do
    pure $
      Just
        Domain.Types.ShuttleInterest.ShuttleInterest
          { companyDomain = companyDomain,
            createdAt = createdAt,
            daysOfWeek = read . Data.Text.unpack <$> daysOfWeek,
            dropAccuracyMeters = dropAccuracyMeters,
            dropAddress = dropAddress,
            dropLat = dropLat,
            dropLocationSource = dropLocationSource,
            dropLon = dropLon,
            dropTime = dropTime,
            eveningOpsRouteId = eveningOpsRouteId,
            eveningOpsStopCode = eveningOpsStopCode,
            eveningRouteId = eveningRouteId,
            eveningStopCode = eveningStopCode,
            eveningTripId = eveningTripId,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            morningOpsRouteId = morningOpsRouteId,
            morningOpsStopCode = morningOpsStopCode,
            morningRouteId = morningRouteId,
            morningStopCode = morningStopCode,
            morningTripId = morningTripId,
            passOrganizationId = Kernel.Types.Id.Id passOrganizationId,
            pausedFrom = pausedFrom,
            pausedUntil = pausedUntil,
            personId = Kernel.Types.Id.Id personId,
            pickupAccuracyMeters = pickupAccuracyMeters,
            pickupAddress = pickupAddress,
            pickupLat = pickupLat,
            pickupLocationSource = pickupLocationSource,
            pickupLon = pickupLon,
            pickupTime = pickupTime,
            previousForm = previousForm,
            startDate = startDate,
            stopCode = stopCode,
            stopLat = stopLat,
            stopLon = stopLon,
            stopName = stopName,
            stopRequestType = stopRequestType,
            stopReviewNote = stopReviewNote,
            stopReviewedAt = stopReviewedAt,
            stopStatus = stopStatus,
            tripType = tripType,
            updatedAt = updatedAt,
            vehiclePreference = vehiclePreference
          }

instance ToTType' Beam.ShuttleInterest Domain.Types.ShuttleInterest.ShuttleInterest where
  toTType' (Domain.Types.ShuttleInterest.ShuttleInterest {..}) = do
    Beam.ShuttleInterestT
      { Beam.companyDomain = companyDomain,
        Beam.createdAt = createdAt,
        Beam.daysOfWeek = map show daysOfWeek,
        Beam.dropAccuracyMeters = dropAccuracyMeters,
        Beam.dropAddress = dropAddress,
        Beam.dropLat = dropLat,
        Beam.dropLocationSource = dropLocationSource,
        Beam.dropLon = dropLon,
        Beam.dropTime = dropTime,
        Beam.eveningOpsRouteId = eveningOpsRouteId,
        Beam.eveningOpsStopCode = eveningOpsStopCode,
        Beam.eveningRouteId = eveningRouteId,
        Beam.eveningStopCode = eveningStopCode,
        Beam.eveningTripId = eveningTripId,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.morningOpsRouteId = morningOpsRouteId,
        Beam.morningOpsStopCode = morningOpsStopCode,
        Beam.morningRouteId = morningRouteId,
        Beam.morningStopCode = morningStopCode,
        Beam.morningTripId = morningTripId,
        Beam.passOrganizationId = Kernel.Types.Id.getId passOrganizationId,
        Beam.pausedFrom = pausedFrom,
        Beam.pausedUntil = pausedUntil,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.pickupAccuracyMeters = pickupAccuracyMeters,
        Beam.pickupAddress = pickupAddress,
        Beam.pickupLat = pickupLat,
        Beam.pickupLocationSource = pickupLocationSource,
        Beam.pickupLon = pickupLon,
        Beam.pickupTime = pickupTime,
        Beam.previousForm = previousForm,
        Beam.startDate = startDate,
        Beam.stopCode = stopCode,
        Beam.stopLat = stopLat,
        Beam.stopLon = stopLon,
        Beam.stopName = stopName,
        Beam.stopRequestType = stopRequestType,
        Beam.stopReviewNote = stopReviewNote,
        Beam.stopReviewedAt = stopReviewedAt,
        Beam.stopStatus = stopStatus,
        Beam.tripType = tripType,
        Beam.updatedAt = updatedAt,
        Beam.vehiclePreference = vehiclePreference
      }
