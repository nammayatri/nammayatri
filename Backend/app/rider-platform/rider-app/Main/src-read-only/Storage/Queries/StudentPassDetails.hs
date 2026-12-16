{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.StudentPassDetails where

import qualified Data.Aeson
import qualified Domain.Types.Person
import qualified Domain.Types.StudentPassDetails
import qualified Domain.Types.UMISStudentDetails
import Kernel.Beam.Functions
import Kernel.External.Encryption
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

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails -> m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findByPersonId personId = do findOneWithKV [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]

findByUmisStudentDetailsId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails) ->
  m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findByUmisStudentDetailsId umisStudentDetailsId = do findOneWithKV [Se.Is Beam.umisStudentDetailsId $ Se.Eq (Kernel.Types.Id.getId <$> umisStudentDetailsId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails -> m (Maybe Domain.Types.StudentPassDetails.StudentPassDetails)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.StudentPassDetails.StudentPassDetails -> m ()
updateByPrimaryKey (Domain.Types.StudentPassDetails.StudentPassDetails {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.applicableRouteIds applicableRouteIds,
      Se.Set Beam.lookupStatus lookupStatus,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.mobileNumberEncrypted (mobileNumber & unEncrypted . encrypted),
      Se.Set Beam.mobileNumberHash (mobileNumber & hash),
      Se.Set Beam.numberOfStages numberOfStages,
      Se.Set Beam.personId (Kernel.Types.Id.getId personId),
      Se.Set Beam.routePairs (Just (Kernel.Prelude.toJSON routePairs)),
      Se.Set Beam.umisStudentDetailsId (Kernel.Types.Id.getId <$> umisStudentDetailsId),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.StudentPassDetails Domain.Types.StudentPassDetails.StudentPassDetails where
  fromTType' (Beam.StudentPassDetailsT {..}) = do
    pure $
      Just
        Domain.Types.StudentPassDetails.StudentPassDetails
          { applicableRouteIds = applicableRouteIds,
            createdAt = createdAt,
            id = Kernel.Types.Id.Id id,
            lookupStatus = lookupStatus,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            mobileNumber = EncryptedHashed (Encrypted mobileNumberEncrypted) mobileNumberHash,
            numberOfStages = numberOfStages,
            personId = Kernel.Types.Id.Id personId,
            routePairs = fromMaybe [] ((\val -> case Data.Aeson.fromJSON val of Data.Aeson.Success x -> Just x; Data.Aeson.Error _ -> Nothing) =<< routePairs),
            umisStudentDetailsId = Kernel.Types.Id.Id <$> umisStudentDetailsId,
            updatedAt = updatedAt
          }

instance ToTType' Beam.StudentPassDetails Domain.Types.StudentPassDetails.StudentPassDetails where
  toTType' (Domain.Types.StudentPassDetails.StudentPassDetails {..}) = do
    Beam.StudentPassDetailsT
      { Beam.applicableRouteIds = applicableRouteIds,
        Beam.createdAt = createdAt,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.lookupStatus = lookupStatus,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.mobileNumberEncrypted = mobileNumber & unEncrypted . encrypted,
        Beam.mobileNumberHash = mobileNumber & hash,
        Beam.numberOfStages = numberOfStages,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.routePairs = Just (Kernel.Prelude.toJSON routePairs),
        Beam.umisStudentDetailsId = Kernel.Types.Id.getId <$> umisStudentDetailsId,
        Beam.updatedAt = updatedAt
      }
