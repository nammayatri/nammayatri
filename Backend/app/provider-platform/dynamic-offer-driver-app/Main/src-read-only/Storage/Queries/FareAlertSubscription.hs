{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.FareAlertSubscription where

import qualified Domain.Types.FareAlertSubscription
import qualified Domain.Types.MerchantOperatingCity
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
import qualified Storage.Beam.FareAlertSubscription as Beam

create :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FareAlertSubscription.FareAlertSubscription -> m ()
create tbl = do
  email <- Kernel.External.Encryption.WithFallback.forceEncrypt tbl.email
  createWithKV (tbl{Domain.Types.FareAlertSubscription.email = email} :: Domain.Types.FareAlertSubscription.FareAlertSubscription)

createMany :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.FareAlertSubscription.FareAlertSubscription] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.FareAlertSubscription.FareAlertSubscription -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.FareAlertSubscription.FareAlertSubscription]
findAllByMerchantOperatingCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findAllByMerchantOperatingCityIdAndAlertTypeAndEmail ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Domain.Types.FareAlertSubscription.FareAlertType ->
  Kernel.Prelude.Text ->
  m [Domain.Types.FareAlertSubscription.FareAlertSubscription]
findAllByMerchantOperatingCityIdAndAlertTypeAndEmail merchantOperatingCityId alertType email = do
  emailHash <- getDbHash email
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.alertType $ Se.Eq alertType,
          Se.Or [Se.Is Beam.emailHash $ Se.Eq (Kernel.Prelude.Just emailHash), Se.Is Beam.email $ Se.Eq (Kernel.Prelude.Just email)]
        ]
    ]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.FareAlertSubscription.FareAlertSubscription ->
  m (Maybe Domain.Types.FareAlertSubscription.FareAlertSubscription)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FareAlertSubscription.FareAlertSubscription -> m ()
updateByPrimaryKey (Domain.Types.FareAlertSubscription.FareAlertSubscription {..}) = do
  (emailEncrypted, emailHash, emailPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTType email
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.alertType alertType,
      Se.Set Beam.emailEncrypted emailEncrypted,
      Se.Set Beam.emailHash emailHash,
      Se.Set Beam.email emailPlain,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.subscribedBy subscribedBy,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.FareAlertSubscription Domain.Types.FareAlertSubscription.FareAlertSubscription where
  fromTType' (Beam.FareAlertSubscriptionT {..}) = do
    email' <- Kernel.External.Encryption.WithFallback.fromTTypeEncryptedHashedWithFallback emailEncrypted emailHash email
    pure $
      Just
        Domain.Types.FareAlertSubscription.FareAlertSubscription
          { alertType = alertType,
            email = email',
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            subscribedBy = subscribedBy,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.FareAlertSubscription Domain.Types.FareAlertSubscription.FareAlertSubscription where
  toTType' (Domain.Types.FareAlertSubscription.FareAlertSubscription {..}) = do
    let ( emailEncrypted,
          emailHash,
          emailPlain
          ) = Kernel.External.Encryption.WithFallback.toTTypeEncryptedHashedWithFallback email
    Beam.FareAlertSubscriptionT
      { Beam.alertType = alertType,
        Beam.emailEncrypted = emailEncrypted,
        Beam.emailHash = emailHash,
        Beam.email = emailPlain,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.subscribedBy = subscribedBy,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
