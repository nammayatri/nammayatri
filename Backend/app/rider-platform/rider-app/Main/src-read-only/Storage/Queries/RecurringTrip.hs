{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.RecurringTrip where

import qualified Data.Text
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.Person
import qualified Domain.Types.RecurringTrip
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.RecurringTrip as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RecurringTrip.RecurringTrip -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.RecurringTrip.RecurringTrip] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.RecurringTrip.RecurringTrip]
findAllByMerchantOperatingCityId limit offset merchantOperatingCityId = do findAllWithOptionsKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)] (Se.Desc Beam.updatedAt) limit offset

findAllByProgramId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) ->
  m [Domain.Types.RecurringTrip.RecurringTrip]
findAllByProgramId limit offset programId = do findAllWithOptionsKV [Se.Is Beam.programId $ Se.Eq (Kernel.Types.Id.getId <$> programId)] (Se.Desc Beam.updatedAt) limit offset

findAllByRiderId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.RecurringTrip.RecurringTrip]
findAllByRiderId riderId = do findAllWithKV [Se.Is Beam.riderId $ Se.Eq (Kernel.Types.Id.getId riderId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip -> m (Maybe Domain.Types.RecurringTrip.RecurringTrip)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RecurringTrip.RecurringTrip -> m ()
updateByPrimaryKey (Domain.Types.RecurringTrip.RecurringTrip {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.activeFrom activeFrom,
      Se.Set Beam.activeUntil activeUntil,
      Se.Set Beam.committedAt committedAt,
      Se.Set Beam.daysOfWeek (map show daysOfWeek),
      Se.Set Beam.discontinueReason discontinueReason,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.pausedFrom pausedFrom,
      Se.Set Beam.pausedUntil pausedUntil,
      Se.Set Beam.programId (Kernel.Types.Id.getId <$> programId),
      Se.Set Beam.replaces (Kernel.Types.Id.getId <$> replaces),
      Se.Set Beam.reviewNote reviewNote,
      Se.Set Beam.reviewedAt reviewedAt,
      Se.Set Beam.riderId (Kernel.Types.Id.getId riderId),
      Se.Set Beam.status status,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehiclePreference vehiclePreference
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.RecurringTrip Domain.Types.RecurringTrip.RecurringTrip where
  fromTType' (Beam.RecurringTripT {..}) = do
    pure $
      Just
        Domain.Types.RecurringTrip.RecurringTrip
          { activeFrom = activeFrom,
            activeUntil = activeUntil,
            committedAt = committedAt,
            createdAt = createdAt,
            daysOfWeek = read . Data.Text.unpack <$> daysOfWeek,
            discontinueReason = discontinueReason,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            pausedFrom = pausedFrom,
            pausedUntil = pausedUntil,
            programId = Kernel.Types.Id.Id <$> programId,
            replaces = Kernel.Types.Id.Id <$> replaces,
            reviewNote = reviewNote,
            reviewedAt = reviewedAt,
            riderId = Kernel.Types.Id.Id riderId,
            status = status,
            updatedAt = updatedAt,
            vehiclePreference = vehiclePreference
          }

instance ToTType' Beam.RecurringTrip Domain.Types.RecurringTrip.RecurringTrip where
  toTType' (Domain.Types.RecurringTrip.RecurringTrip {..}) = do
    Beam.RecurringTripT
      { Beam.activeFrom = activeFrom,
        Beam.activeUntil = activeUntil,
        Beam.committedAt = committedAt,
        Beam.createdAt = createdAt,
        Beam.daysOfWeek = map show daysOfWeek,
        Beam.discontinueReason = discontinueReason,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.pausedFrom = pausedFrom,
        Beam.pausedUntil = pausedUntil,
        Beam.programId = Kernel.Types.Id.getId <$> programId,
        Beam.replaces = Kernel.Types.Id.getId <$> replaces,
        Beam.reviewNote = reviewNote,
        Beam.reviewedAt = reviewedAt,
        Beam.riderId = Kernel.Types.Id.getId riderId,
        Beam.status = status,
        Beam.updatedAt = updatedAt,
        Beam.vehiclePreference = vehiclePreference
      }
