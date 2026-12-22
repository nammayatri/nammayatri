{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.PurchasedPass (module Storage.Queries.PurchasedPass, module ReExport) where

import qualified Data.Aeson
import qualified Domain.Types.OnePassJourney
import qualified Domain.Types.Person
import qualified Domain.Types.PurchasedPass
import qualified IssueManagement.Domain.Types.MediaFile
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.PurchasedPass as Beam
import Storage.Queries.PurchasedPassExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PurchasedPass.PurchasedPass -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.PurchasedPass.PurchasedPass] -> m ()
createMany = traverse_ create

findAllByPersonIdsAndStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Kernel.Types.Id.Id Domain.Types.Person.Person] ->
  Domain.Types.PurchasedPass.StatusType ->
  m [Domain.Types.PurchasedPass.PurchasedPass]
findAllByPersonIdsAndStatus personId status = do findAllWithKV [Se.And [Se.Is Beam.personId $ Se.In (Kernel.Types.Id.getId <$> personId), Se.Is Beam.status $ Se.Eq status]]

findByPassNumber :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Int -> m (Maybe Domain.Types.PurchasedPass.PurchasedPass)
findByPassNumber passNumber = do findOneWithKV [Se.Is Beam.passNumber $ Se.Eq passNumber]

updateActivatedAt :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass -> m ()
updateActivatedAt activatedAt id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.activatedAt activatedAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDeviceSwitchCount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass -> m ()
updateDeviceSwitchCount deviceSwitchCount id = do
  _now <- getCurrentTime
  updateWithKV [Se.Set Beam.deviceSwitchCount (Just deviceSwitchCount), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePassPhotoMediaIdById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  m ()
updatePassPhotoMediaIdById passPhotoMediaId id = do
  _now <- getCurrentTime
  updateWithKV [Se.Set Beam.passPhotoMediaId (Kernel.Types.Id.getId <$> passPhotoMediaId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePersonIdById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass -> m ()
updatePersonIdById personId id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.personId (Kernel.Types.Id.getId personId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePrefSrcAndDestById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  m ()
updatePrefSrcAndDestById preferredSource preferredDestination id = do
  _now <- getCurrentTime
  updateWithKV [Se.Set Beam.preferredSource preferredSource, Se.Set Beam.preferredDestination preferredDestination, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateSavedJourneysById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe [Domain.Types.OnePassJourney.SavedJourney] ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  m ()
updateSavedJourneysById savedJourneys id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.savedJourneys (Data.Aeson.toJSON <$> savedJourneys), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass -> m (Maybe Domain.Types.PurchasedPass.PurchasedPass)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PurchasedPass.PurchasedPass -> m ()
updateByPrimaryKey (Domain.Types.PurchasedPass.PurchasedPass {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.activatedAt activatedAt,
      Se.Set Beam.applicableVehicleServiceTiers applicableVehicleServiceTiers,
      Se.Set Beam.benefitDescription benefitDescription,
      Se.Set Beam.benefitType benefitType,
      Se.Set Beam.benefitValue benefitValue,
      Se.Set Beam.currentPaymentOrderId (Kernel.Types.Id.getId <$> currentPaymentOrderId),
      Se.Set Beam.deviceId deviceId,
      Se.Set Beam.deviceSwitchCount (Just deviceSwitchCount),
      Se.Set Beam.endDate endDate,
      Se.Set Beam.maxValidDays maxValidDays,
      Se.Set Beam.maxValidTrips maxValidTrips,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.passAmount passAmount,
      Se.Set Beam.passCode passCode,
      Se.Set Beam.passDescription passDescription,
      Se.Set Beam.passName passName,
      Se.Set Beam.passNumber passNumber,
      Se.Set Beam.passPhotoMediaId (Kernel.Types.Id.getId <$> passPhotoMediaId),
      Se.Set Beam.passTypeId (Kernel.Types.Id.getId passTypeId),
      Se.Set Beam.personId (Kernel.Types.Id.getId personId),
      Se.Set Beam.preferredDestination preferredDestination,
      Se.Set Beam.preferredSource preferredSource,
      Se.Set Beam.profilePicture profilePicture,
      Se.Set Beam.savedJourneys (Data.Aeson.toJSON <$> savedJourneys),
      Se.Set Beam.startDate startDate,
      Se.Set Beam.status status,
      Se.Set Beam.usedTripCount usedTripCount,
      Se.Set Beam.vehicleType (Kernel.Prelude.Just vehicleType),
      Se.Set Beam.verificationValidity (Just verificationValidity),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
