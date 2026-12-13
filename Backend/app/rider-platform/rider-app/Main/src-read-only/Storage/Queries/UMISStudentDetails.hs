{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.UMISStudentDetails where

import qualified Domain.Types.UMISStudentDetails
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.UMISStudentDetails as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.UMISStudentDetails.UMISStudentDetails -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.UMISStudentDetails.UMISStudentDetails] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails -> m (Maybe Domain.Types.UMISStudentDetails.UMISStudentDetails)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByRecordHash :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.External.Encryption.DbHash -> m (Maybe Domain.Types.UMISStudentDetails.UMISStudentDetails)
findByRecordHash recordHash = do findOneWithKV [Se.Is Beam.recordHash $ Se.Eq recordHash]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails -> m (Maybe Domain.Types.UMISStudentDetails.UMISStudentDetails)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.UMISStudentDetails.UMISStudentDetails -> m ()
updateByPrimaryKey (Domain.Types.UMISStudentDetails.UMISStudentDetails {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.academicYearOfJoining academicYearOfJoining,
      Se.Set Beam.communicationAddressDistrict communicationAddressDistrict,
      Se.Set Beam.communicationAddressVillage communicationAddressVillage,
      Se.Set Beam.communicationPostalAddress communicationPostalAddress,
      Se.Set Beam.currentStatusOfStudent currentStatusOfStudent,
      Se.Set Beam.emailIdEncrypted (((emailId <&> unEncrypted . Kernel.External.Encryption.encrypted))),
      Se.Set Beam.emailIdHash ((emailId <&> Kernel.External.Encryption.hash)),
      Se.Set Beam.gender gender,
      Se.Set Beam.instituteId instituteId,
      Se.Set Beam.instituteName instituteName,
      Se.Set Beam.lastFetchedAt lastFetchedAt,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.recordHash recordHash,
      Se.Set Beam.studentName studentName,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.UMISStudentDetails Domain.Types.UMISStudentDetails.UMISStudentDetails where
  fromTType' (Beam.UMISStudentDetailsT {..}) = do
    pure $
      Just
        Domain.Types.UMISStudentDetails.UMISStudentDetails
          { academicYearOfJoining = academicYearOfJoining,
            communicationAddressDistrict = communicationAddressDistrict,
            communicationAddressVillage = communicationAddressVillage,
            communicationPostalAddress = communicationPostalAddress,
            createdAt = createdAt,
            currentStatusOfStudent = currentStatusOfStudent,
            emailId = EncryptedHashed <$> (Encrypted <$> emailIdEncrypted) <*> emailIdHash,
            gender = gender,
            id = Kernel.Types.Id.Id id,
            instituteId = instituteId,
            instituteName = instituteName,
            lastFetchedAt = lastFetchedAt,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            recordHash = recordHash,
            studentName = studentName,
            updatedAt = updatedAt
          }

instance ToTType' Beam.UMISStudentDetails Domain.Types.UMISStudentDetails.UMISStudentDetails where
  toTType' (Domain.Types.UMISStudentDetails.UMISStudentDetails {..}) = do
    Beam.UMISStudentDetailsT
      { Beam.academicYearOfJoining = academicYearOfJoining,
        Beam.communicationAddressDistrict = communicationAddressDistrict,
        Beam.communicationAddressVillage = communicationAddressVillage,
        Beam.communicationPostalAddress = communicationPostalAddress,
        Beam.createdAt = createdAt,
        Beam.currentStatusOfStudent = currentStatusOfStudent,
        Beam.emailIdEncrypted = ((emailId <&> unEncrypted . Kernel.External.Encryption.encrypted)),
        Beam.emailIdHash = (emailId <&> Kernel.External.Encryption.hash),
        Beam.gender = gender,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.instituteId = instituteId,
        Beam.instituteName = instituteName,
        Beam.lastFetchedAt = lastFetchedAt,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.recordHash = recordHash,
        Beam.studentName = studentName,
        Beam.updatedAt = updatedAt
      }
