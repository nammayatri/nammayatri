{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.IffcoTokioInsurance (module Storage.Queries.IffcoTokioInsurance, module ReExport) where

import qualified Domain.Types.IffcoTokioInsurance
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import qualified Kernel.External.Encryption.WithFallback
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.IffcoTokioInsurance as Beam
import Storage.Queries.IffcoTokioInsuranceExtra as ReExport

create :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance -> m ()
create tbl = do
  certificateNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.certificateNumber
  createWithKV (tbl{Domain.Types.IffcoTokioInsurance.certificateNumber = certificateNumber} :: Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance)

createMany :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance] -> m ()
createMany = traverse_ create

findAllByCertificateNumber :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m [Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance]
findAllByCertificateNumber certificateNumber = do
  certificateNumberHash <- getDbHash certificateNumber
  findAllWithKV [Se.Or [Se.Is Beam.certificateNumberHash $ Se.Eq (Kernel.Prelude.Just certificateNumberHash), Se.Is Beam.certificateNumber $ Se.Eq (Kernel.Prelude.Just certificateNumber)]]

findAllByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance]
findAllByDriverId driverId = do findAllWithKV [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findByInvoiceRequestNumber :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m (Maybe Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance)
findByInvoiceRequestNumber invoiceRequestNumber = do findOneWithKV [Se.Is Beam.invoiceRequestNumber $ Se.Eq invoiceRequestNumber]

updateByInvoiceRequestNumber ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Domain.Types.IffcoTokioInsurance.IffcoTokioInsuranceStatus ->
  Kernel.Prelude.Text ->
  m ()
updateByInvoiceRequestNumber certificateNumber declarationId iffcoStatus insuranceStatus invoiceRequestNumber = do
  ( certificateNumberEncrypted,
    certificateNumberHash,
    certificateNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb certificateNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.certificateNumberEncrypted certificateNumberEncrypted,
      Se.Set Beam.certificateNumberHash certificateNumberHash,
      Se.Set Beam.certificateNumber certificateNumberPlain,
      Se.Set Beam.declarationId declarationId,
      Se.Set Beam.iffcoStatus iffcoStatus,
      Se.Set Beam.insuranceStatus insuranceStatus,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.invoiceRequestNumber $ Se.Eq invoiceRequestNumber]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance ->
  m (Maybe Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance -> m ()
updateByPrimaryKey (Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance {..}) = do
  ( certificateNumberEncrypted,
    certificateNumberHash,
    certificateNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb certificateNumber
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.certificateNumberEncrypted certificateNumberEncrypted,
      Se.Set Beam.certificateNumberHash certificateNumberHash,
      Se.Set Beam.certificateNumber certificateNumberPlain,
      Se.Set Beam.declarationId declarationId,
      Se.Set Beam.driverId (Kernel.Types.Id.getId driverId),
      Se.Set Beam.iffcoStatus iffcoStatus,
      Se.Set Beam.insuranceStatus insuranceStatus,
      Se.Set Beam.invoiceRequestNumber invoiceRequestNumber,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
