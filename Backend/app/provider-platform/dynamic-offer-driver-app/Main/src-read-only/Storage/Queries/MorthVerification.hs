{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.MorthVerification where

import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MorthVerification
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.MorthVerification as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.MorthVerification.MorthVerification -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.MorthVerification.MorthVerification] -> m ()
createMany = traverse_ create

deleteByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
deleteByPersonId driverId = do deleteWithKV [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findAllByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.MorthVerification.MorthVerification]
findAllByDriverId driverId = do findAllWithKV [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findAllByDriverIdAndDocType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.DocumentVerificationConfig.DocumentType ->
  m [Domain.Types.MorthVerification.MorthVerification]
findAllByDriverIdAndDocType driverId docType = do findAllWithKV [Se.And [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId), Se.Is Beam.docType $ Se.Eq docType]]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.MorthVerification.MorthVerification -> m (Maybe Domain.Types.MorthVerification.MorthVerification)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByRequestId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Domain.Types.MorthVerification.MorthVerification)
findByRequestId requestId = do findOneWithKV [Se.Is Beam.requestId $ Se.Eq requestId]

findLatestByDriverIdAndDocType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.DocumentVerificationConfig.DocumentType ->
  m [Domain.Types.MorthVerification.MorthVerification]
findLatestByDriverIdAndDocType limit offset driverId docType = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId),
          Se.Is Beam.docType $ Se.Eq docType
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findLatestByDriverIdAndDocTypeAndDocumentNumber ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.DocumentVerificationConfig.DocumentType ->
  Kernel.External.Encryption.DbHash ->
  m [Domain.Types.MorthVerification.MorthVerification]
findLatestByDriverIdAndDocTypeAndDocumentNumber limit offset driverId docType documentNumberHashBeam = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId),
          Se.Is Beam.docType $ Se.Eq docType,
          Se.Is Beam.documentNumberHash $ Se.Eq documentNumberHashBeam
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

updateMerchantIdAndCityIdByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateMerchantIdAndCityIdByDriverId merchantId merchantOperatingCityId driverId = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.merchantId (Kernel.Types.Id.getId <$> merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId <$> merchantOperatingCityId),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

updateRetryCountById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.MorthVerification.MorthVerification -> m ()
updateRetryCountById retryCount id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.retryCount retryCount, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatusById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.MorthVerification.MorthVerification -> m ()
updateStatusById status id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.MorthVerification.MorthVerification -> m (Maybe Domain.Types.MorthVerification.MorthVerification)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.MorthVerification.MorthVerification -> m ()
updateByPrimaryKey (Domain.Types.MorthVerification.MorthVerification {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.airConditioned airConditioned,
      Se.Set Beam.docType docType,
      Se.Set Beam.documentImageId1 (Kernel.Types.Id.getId <$> documentImageId1),
      Se.Set Beam.documentImageId2 (Kernel.Types.Id.getId <$> documentImageId2),
      Se.Set Beam.documentNumberEncrypted (unEncrypted . (.encrypted) $ documentNumber),
      Se.Set Beam.documentNumberHash ((.hash) documentNumber),
      Se.Set Beam.driverDateOfBirth driverDateOfBirth,
      Se.Set Beam.driverId (Kernel.Types.Id.getId driverId),
      Se.Set Beam.imageExtractionValidation imageExtractionValidation,
      Se.Set Beam.issueDateOnDoc issueDateOnDoc,
      Se.Set Beam.message message,
      Se.Set Beam.morthResponse morthResponse,
      Se.Set Beam.nameOnCard nameOnCard,
      Se.Set Beam.oxygen oxygen,
      Se.Set Beam.requestId requestId,
      Se.Set Beam.retryCount retryCount,
      Se.Set Beam.status status,
      Se.Set Beam.statusCode statusCode,
      Se.Set Beam.vehicleCategory vehicleCategory,
      Se.Set Beam.ventilator ventilator,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId <$> merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId <$> merchantOperatingCityId),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.MorthVerification Domain.Types.MorthVerification.MorthVerification where
  fromTType' (Beam.MorthVerificationT {..}) = do
    pure $
      Just
        Domain.Types.MorthVerification.MorthVerification
          { airConditioned = airConditioned,
            docType = docType,
            documentImageId1 = Kernel.Types.Id.Id <$> documentImageId1,
            documentImageId2 = Kernel.Types.Id.Id <$> documentImageId2,
            documentNumber = EncryptedHashed (Encrypted documentNumberEncrypted) documentNumberHash,
            driverDateOfBirth = driverDateOfBirth,
            driverId = Kernel.Types.Id.Id driverId,
            id = Kernel.Types.Id.Id id,
            imageExtractionValidation = imageExtractionValidation,
            issueDateOnDoc = issueDateOnDoc,
            message = message,
            morthResponse = morthResponse,
            nameOnCard = nameOnCard,
            oxygen = oxygen,
            requestId = requestId,
            retryCount = retryCount,
            status = status,
            statusCode = statusCode,
            vehicleCategory = vehicleCategory,
            ventilator = ventilator,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.MorthVerification Domain.Types.MorthVerification.MorthVerification where
  toTType' (Domain.Types.MorthVerification.MorthVerification {..}) = do
    Beam.MorthVerificationT
      { Beam.airConditioned = airConditioned,
        Beam.docType = docType,
        Beam.documentImageId1 = Kernel.Types.Id.getId <$> documentImageId1,
        Beam.documentImageId2 = Kernel.Types.Id.getId <$> documentImageId2,
        Beam.documentNumberEncrypted = unEncrypted . (.encrypted) $ documentNumber,
        Beam.documentNumberHash = (.hash) documentNumber,
        Beam.driverDateOfBirth = driverDateOfBirth,
        Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.imageExtractionValidation = imageExtractionValidation,
        Beam.issueDateOnDoc = issueDateOnDoc,
        Beam.message = message,
        Beam.morthResponse = morthResponse,
        Beam.nameOnCard = nameOnCard,
        Beam.oxygen = oxygen,
        Beam.requestId = requestId,
        Beam.retryCount = retryCount,
        Beam.status = status,
        Beam.statusCode = statusCode,
        Beam.vehicleCategory = vehicleCategory,
        Beam.ventilator = ventilator,
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
