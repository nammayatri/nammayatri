{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DriverGovtScheme where

import qualified Domain.Types.DriverGovtScheme
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DriverGovtScheme as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DriverGovtScheme.DriverGovtScheme -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DriverGovtScheme.DriverGovtScheme] -> m ()
createMany = traverse_ create

deleteByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
deleteByDriverId driverId = do deleteWithKV [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findByDriverIdAndScheme ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.DriverGovtScheme.GovtScheme ->
  m (Maybe Domain.Types.DriverGovtScheme.DriverGovtScheme)
findByDriverIdAndScheme driverId scheme = do findOneWithKV [Se.And [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId), Se.Is Beam.scheme $ Se.Eq scheme]]

updateConsent ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Domain.Types.DriverGovtScheme.SchemeConsentStatus ->
  Kernel.Types.Id.Id Domain.Types.DriverGovtScheme.DriverGovtScheme ->
  m ()
updateConsent consentStatus id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.consentStatus consentStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.DriverGovtScheme.DriverGovtScheme -> m (Maybe Domain.Types.DriverGovtScheme.DriverGovtScheme)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DriverGovtScheme.DriverGovtScheme -> m ()
updateByPrimaryKey (Domain.Types.DriverGovtScheme.DriverGovtScheme {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.consentStatus consentStatus,
      Se.Set Beam.driverId (Kernel.Types.Id.getId driverId),
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.panNumberEncrypted (panNumber <&> unEncrypted . (.encrypted)),
      Se.Set Beam.panNumberHash (panNumber <&> (.hash)),
      Se.Set Beam.pranNumberEncrypted (pranNumber <&> unEncrypted . (.encrypted)),
      Se.Set Beam.pranNumberHash (pranNumber <&> (.hash)),
      Se.Set Beam.scheme scheme,
      Se.Set Beam.uanNumberEncrypted (uanNumber <&> unEncrypted . (.encrypted)),
      Se.Set Beam.uanNumberHash (uanNumber <&> (.hash)),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.DriverGovtScheme Domain.Types.DriverGovtScheme.DriverGovtScheme where
  fromTType' (Beam.DriverGovtSchemeT {..}) = do
    pure $
      Just
        Domain.Types.DriverGovtScheme.DriverGovtScheme
          { consentStatus = consentStatus,
            createdAt = createdAt,
            driverId = Kernel.Types.Id.Id driverId,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            panNumber = EncryptedHashed <$> (Encrypted <$> panNumberEncrypted) <*> panNumberHash,
            pranNumber = EncryptedHashed <$> (Encrypted <$> pranNumberEncrypted) <*> pranNumberHash,
            scheme = scheme,
            uanNumber = EncryptedHashed <$> (Encrypted <$> uanNumberEncrypted) <*> uanNumberHash,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DriverGovtScheme Domain.Types.DriverGovtScheme.DriverGovtScheme where
  toTType' (Domain.Types.DriverGovtScheme.DriverGovtScheme {..}) = do
    Beam.DriverGovtSchemeT
      { Beam.consentStatus = consentStatus,
        Beam.createdAt = createdAt,
        Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.panNumberEncrypted = panNumber <&> unEncrypted . (.encrypted),
        Beam.panNumberHash = panNumber <&> (.hash),
        Beam.pranNumberEncrypted = pranNumber <&> unEncrypted . (.encrypted),
        Beam.pranNumberHash = pranNumber <&> (.hash),
        Beam.scheme = scheme,
        Beam.uanNumberEncrypted = uanNumber <&> unEncrypted . (.encrypted),
        Beam.uanNumberHash = uanNumber <&> (.hash),
        Beam.updatedAt = updatedAt
      }
