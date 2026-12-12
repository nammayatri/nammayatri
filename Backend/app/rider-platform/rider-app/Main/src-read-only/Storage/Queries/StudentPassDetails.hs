{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.StudentPassDetails where

import qualified Data.Aeson
import qualified Domain.Types.Person
import qualified Domain.Types.StudentPassDetails
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.StudentPassDetails as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.StudentPassDetails.StudentPassDetails -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.StudentPassDetails.StudentPassDetails] -> m ()
createMany = traverse_ create

findAllByMobileNumberHash :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.External.Encryption.DbHash -> m [Domain.Types.StudentPassDetails.StudentPassDetails]
findAllByMobileNumberHash mobileNumberHashBeam = do findAllWithKV [Se.Is Beam.mobileNumberHash $ Se.Eq mobileNumberHashBeam]

findAllByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.StudentPassDetails.StudentPassDetails]
findAllByPersonId personId = do findAllWithKV [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]

findAllByPersonIdAndLookupStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.StudentPassDetails.StudentPassDetailsStatus ->
  m [Domain.Types.StudentPassDetails.StudentPassDetails]
findAllByPersonIdAndLookupStatus personId lookupStatus = do findAllWithKV [Se.And [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId), Se.Is Beam.lookupStatus $ Se.Eq lookupStatus]]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails -> m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateLookupStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.StudentPassDetails.StudentPassDetailsStatus ->
  Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails ->
  m ()
updateLookupStatus lookupStatus id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.lookupStatus lookupStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails -> m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.StudentPassDetails.StudentPassDetails -> m ()
updateByPrimaryKey (Domain.Types.StudentPassDetails.StudentPassDetails {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.academicYearOfJoining academicYearOfJoining,
      Se.Set Beam.applicableRouteIds applicableRouteIds,
      Se.Set Beam.communicationAddressDistrict communicationAddressDistrict,
      Se.Set Beam.communicationAddressVillage communicationAddressVillage,
      Se.Set Beam.communicationPostalAddress communicationPostalAddress,
      Se.Set Beam.currentStatusOfStudent currentStatusOfStudent,
      Se.Set Beam.emailIdEncrypted (emailId <&> unEncrypted . Kernel.External.Encryption.encrypted),
      Se.Set Beam.emailIdHash (emailId <&> Kernel.External.Encryption.hash),
      Se.Set Beam.gender gender,
      Se.Set Beam.instituteId instituteId,
      Se.Set Beam.instituteName instituteName,
      Se.Set Beam.lastFetchedAt lastFetchedAt,
      Se.Set Beam.lookupStatus lookupStatus,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.mobileNumberEncrypted (mobileNumber & unEncrypted . encrypted),
      Se.Set Beam.mobileNumberHash (mobileNumber & hash),
      Se.Set Beam.numberOfStages numberOfStages,
      Se.Set Beam.personId (Kernel.Types.Id.getId personId),
      Se.Set Beam.routePairs (Just (Kernel.Prelude.toJSON routePairs)),
      Se.Set Beam.studentName studentName,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.StudentPassDetails Domain.Types.StudentPassDetails.StudentPassDetails where
  fromTType' (Beam.StudentPassDetailsT {..}) = do
    pure $
      Just
        Domain.Types.StudentPassDetails.StudentPassDetails
          { academicYearOfJoining = academicYearOfJoining,
            applicableRouteIds = applicableRouteIds,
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
            lookupStatus = lookupStatus,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            mobileNumber = EncryptedHashed (Encrypted mobileNumberEncrypted) mobileNumberHash,
            numberOfStages = numberOfStages,
            personId = Kernel.Types.Id.Id personId,
            routePairs = fromMaybe [] ((\val -> case Data.Aeson.fromJSON val of Data.Aeson.Success x -> Just x; Data.Aeson.Error _ -> Nothing) =<< routePairs),
            studentName = studentName,
            updatedAt = updatedAt
          }

instance ToTType' Beam.StudentPassDetails Domain.Types.StudentPassDetails.StudentPassDetails where
  toTType' (Domain.Types.StudentPassDetails.StudentPassDetails {..}) = do
    Beam.StudentPassDetailsT
      { Beam.academicYearOfJoining = academicYearOfJoining,
        Beam.applicableRouteIds = applicableRouteIds,
        Beam.communicationAddressDistrict = communicationAddressDistrict,
        Beam.communicationAddressVillage = communicationAddressVillage,
        Beam.communicationPostalAddress = communicationPostalAddress,
        Beam.createdAt = createdAt,
        Beam.currentStatusOfStudent = currentStatusOfStudent,
        Beam.emailIdEncrypted = emailId <&> unEncrypted . Kernel.External.Encryption.encrypted,
        Beam.emailIdHash = emailId <&> Kernel.External.Encryption.hash,
        Beam.gender = gender,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.instituteId = instituteId,
        Beam.instituteName = instituteName,
        Beam.lastFetchedAt = lastFetchedAt,
        Beam.lookupStatus = lookupStatus,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.mobileNumberEncrypted = mobileNumber & unEncrypted . encrypted,
        Beam.mobileNumberHash = mobileNumber & hash,
        Beam.numberOfStages = numberOfStages,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.routePairs = Just (Kernel.Prelude.toJSON routePairs),
        Beam.studentName = studentName,
        Beam.updatedAt = updatedAt
      }
