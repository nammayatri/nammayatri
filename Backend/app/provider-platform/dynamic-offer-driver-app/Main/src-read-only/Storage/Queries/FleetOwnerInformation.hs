{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.FleetOwnerInformation (module Storage.Queries.FleetOwnerInformation, module ReExport) where

import qualified Domain.Types.DriverInformation
import qualified Domain.Types.FleetOwnerInformation
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import qualified Kernel.External.Encryption.WithFallback
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FleetOwnerInformation as Beam
import Storage.Queries.FleetOwnerInformationExtra as ReExport

create :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FleetOwnerInformation.FleetOwnerInformation -> m ()
create tbl = do
  aadhaarNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.aadhaarNumber
  businessLicenseNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.businessLicenseNumber
  gstNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.gstNumber
  panNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.panNumber
  createWithKV
    ( tbl{Domain.Types.FleetOwnerInformation.aadhaarNumber = aadhaarNumber,
          Domain.Types.FleetOwnerInformation.businessLicenseNumber = businessLicenseNumber,
          Domain.Types.FleetOwnerInformation.gstNumber = gstNumber,
          Domain.Types.FleetOwnerInformation.panNumber = panNumber
         } ::
        Domain.Types.FleetOwnerInformation.FleetOwnerInformation
    )

createMany :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.FleetOwnerInformation.FleetOwnerInformation] -> m ()
createMany = traverse_ create

deleteByFleetOwnerPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
deleteByFleetOwnerPersonId fleetOwnerPersonId = do deleteWithKV [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

findAllByMerchantIdAndContactMobileNumber ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findAllByMerchantIdAndContactMobileNumber merchantId contactMobileNumberHashBeam = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId),
          Se.Is Beam.contactMobileNumberHash $ Se.Eq contactMobileNumberHashBeam
        ]
    ]

findAllByPrimaryKeys :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Kernel.Types.Id.Id Domain.Types.Person.Person] -> m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findAllByPrimaryKeys fleetOwnerPersonId = do findAllWithKV [Se.Is Beam.fleetOwnerPersonId $ Se.In (Kernel.Types.Id.getId <$> fleetOwnerPersonId)]

updateAadhaarImage ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateAadhaarImage aadhaarNumber aadhaarFrontImageId aadhaarBackImageId fleetOwnerPersonId = do
  ( aadhaarNumberEncrypted,
    aadhaarNumberHash,
    aadhaarNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb aadhaarNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.aadhaarNumberEncrypted aadhaarNumberEncrypted,
      Se.Set Beam.aadhaarNumberHash aadhaarNumberHash,
      Se.Set Beam.aadhaarNumber aadhaarNumberPlain,
      Se.Set Beam.aadhaarFrontImageId aadhaarFrontImageId,
      Se.Set Beam.aadhaarBackImageId aadhaarBackImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateBusinessLicenseImage :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateBusinessLicenseImage businessLicenseImageId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.businessLicenseImageId businessLicenseImageId, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateBusinessLicenseImageAndNumber ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateBusinessLicenseImageAndNumber businessLicenseImageId businessLicenseNumber fleetOwnerPersonId = do
  ( businessLicenseNumberEncrypted,
    businessLicenseNumberHash,
    businessLicenseNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb businessLicenseNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.businessLicenseImageId businessLicenseImageId,
      Se.Set Beam.businessLicenseNumberEncrypted businessLicenseNumberEncrypted,
      Se.Set Beam.businessLicenseNumberHash businessLicenseNumberHash,
      Se.Set Beam.businessLicenseNumber businessLicenseNumberPlain,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateBusinessLicenseNumberById ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateBusinessLicenseNumberById businessLicenseNumber fleetOwnerPersonId = do
  ( businessLicenseNumberEncrypted,
    businessLicenseNumberHash,
    businessLicenseNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb businessLicenseNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.businessLicenseNumberEncrypted businessLicenseNumberEncrypted,
      Se.Set Beam.businessLicenseNumberHash businessLicenseNumberHash,
      Se.Set Beam.businessLicenseNumber businessLicenseNumberPlain,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateContact ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashed Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashed Kernel.Prelude.Text) ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateContact contactMobileCountryCode contactMobileNumber contactEmail fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.contactMobileCountryCode contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (contactMobileNumber <&> unEncrypted . encrypted),
      Se.Set Beam.contactMobileNumberHash (contactMobileNumber <&> hash),
      Se.Set Beam.contactEmailEncrypted (contactEmail <&> unEncrypted . encrypted),
      Se.Set Beam.contactEmailHash (contactEmail <&> hash),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetNameAndContact ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashed Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashed Kernel.Prelude.Text) ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateFleetNameAndContact fleetName contactMobileCountryCode contactMobileNumber contactEmail fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.fleetName fleetName,
      Se.Set Beam.contactMobileCountryCode contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (contactMobileNumber <&> unEncrypted . encrypted),
      Se.Set Beam.contactMobileNumberHash (contactMobileNumber <&> hash),
      Se.Set Beam.contactEmailEncrypted (contactEmail <&> unEncrypted . encrypted),
      Se.Set Beam.contactEmailHash (contactEmail <&> hash),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerInfo :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FleetOwnerInformation.FleetOwnerInformation -> m ()
updateFleetOwnerInfo (Domain.Types.FleetOwnerInformation.FleetOwnerInformation {..}) = do
  ( businessLicenseNumberEncrypted,
    businessLicenseNumberHash,
    businessLicenseNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb businessLicenseNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.stripeIdNumberEncrypted (stripeIdNumber <&> unEncrypted . encrypted),
      Se.Set Beam.stripeIdNumberHash (stripeIdNumber <&> hash),
      Se.Set Beam.stripeAddress (Kernel.Prelude.fmap toJSON stripeAddress),
      Se.Set Beam.fleetDob fleetDob,
      Se.Set Beam.fleetName fleetName,
      Se.Set Beam.fleetType fleetType,
      Se.Set Beam.businessLicenseNumberEncrypted businessLicenseNumberEncrypted,
      Se.Set Beam.businessLicenseNumberHash businessLicenseNumberHash,
      Se.Set Beam.businessLicenseNumber businessLicenseNumberPlain,
      Se.Set Beam.vatNumber vatNumber,
      Se.Set Beam.address address,
      Se.Set Beam.addressState addressState,
      Se.Set Beam.addressDocumentType addressDocumentType,
      Se.Set Beam.contactMobileCountryCode contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (contactMobileNumber <&> unEncrypted . encrypted),
      Se.Set Beam.contactMobileNumberHash (contactMobileNumber <&> hash),
      Se.Set Beam.contactEmailEncrypted (contactEmail <&> unEncrypted . encrypted),
      Se.Set Beam.contactEmailHash (contactEmail <&> hash),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerOnboarding :: (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FleetOwnerInformation.FleetOwnerInformation -> m ()
updateFleetOwnerOnboarding (Domain.Types.FleetOwnerInformation.FleetOwnerInformation {..}) = do
  ( aadhaarNumberEncrypted,
    aadhaarNumberHash,
    aadhaarNumberPlain
    ) <-
    Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb aadhaarNumber
  (businessLicenseNumberEncrypted, businessLicenseNumberHash, businessLicenseNumberPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb businessLicenseNumber
  (gstNumberEncrypted, gstNumberHash, gstNumberPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb gstNumber
  (panNumberEncrypted, panNumberHash, panNumberPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb panNumber
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.aadhaarBackImageId aadhaarBackImageId,
      Se.Set Beam.aadhaarFrontImageId aadhaarFrontImageId,
      Se.Set Beam.aadhaarNumberEncrypted aadhaarNumberEncrypted,
      Se.Set Beam.aadhaarNumberHash aadhaarNumberHash,
      Se.Set Beam.aadhaarNumber aadhaarNumberPlain,
      Se.Set Beam.blocked blocked,
      Se.Set Beam.businessLicenseImageId businessLicenseImageId,
      Se.Set Beam.businessLicenseNumberEncrypted businessLicenseNumberEncrypted,
      Se.Set Beam.businessLicenseNumberHash businessLicenseNumberHash,
      Se.Set Beam.businessLicenseNumber businessLicenseNumberPlain,
      Se.Set Beam.enabled enabled,
      Se.Set Beam.fleetType fleetType,
      Se.Set Beam.gstImageId gstImageId,
      Se.Set Beam.gstNumberEncrypted gstNumberEncrypted,
      Se.Set Beam.gstNumberHash gstNumberHash,
      Se.Set Beam.gstNumber gstNumberPlain,
      Se.Set Beam.vatNumber vatNumber,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.panImageId panImageId,
      Se.Set Beam.panNumberEncrypted panNumberEncrypted,
      Se.Set Beam.panNumberHash panNumberHash,
      Se.Set Beam.panNumber panNumberPlain,
      Se.Set Beam.tdsRate tdsRate,
      Se.Set Beam.referredByOperatorId referredByOperatorId,
      Se.Set Beam.registeredAt registeredAt,
      Se.Set Beam.verified verified,
      Se.Set Beam.createdAt createdAt,
      Se.Set Beam.fleetName fleetName,
      Se.Set Beam.address address,
      Se.Set Beam.addressState addressState,
      Se.Set Beam.addressDocumentType addressDocumentType,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerVerifiedStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateFleetOwnerVerifiedStatus verified fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.verified verified, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetType :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FleetOwnership.FleetType -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateFleetType fleetType fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.fleetType fleetType, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateGstImage ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateGstImage gstNumber gstImageId fleetOwnerPersonId = do
  (gstNumberEncrypted, gstNumberHash, gstNumberPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb gstNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.gstNumberEncrypted gstNumberEncrypted,
      Se.Set Beam.gstNumberHash gstNumberHash,
      Se.Set Beam.gstNumber gstNumberPlain,
      Se.Set Beam.gstImageId gstImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateIsNew :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateIsNew isNew fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.isNew isNew, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateLatestScheduledCommissionAggregationPeriodEnd ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateLatestScheduledCommissionAggregationPeriodEnd latestScheduledCommissionAggregationPeriodEnd fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.latestScheduledCommissionAggregationPeriodEnd latestScheduledCommissionAggregationPeriodEnd,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateLocalAddressDetails ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.IndianState ->
  Kernel.Prelude.Maybe Domain.Types.DriverInformation.AddressDocumentType ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateLocalAddressDetails address addressState addressDocumentType fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.address address,
      Se.Set Beam.addressState addressState,
      Se.Set Beam.addressDocumentType addressDocumentType,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updatePanImage ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallback Kernel.Prelude.Text) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updatePanImage panNumber panImageId fleetOwnerPersonId = do
  (panNumberEncrypted, panNumberHash, panNumberPlain) <- Kernel.External.Encryption.WithFallback.forceEncryptToTTypeMb panNumber
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.panNumberEncrypted panNumberEncrypted,
      Se.Set Beam.panNumberHash panNumberHash,
      Se.Set Beam.panNumber panNumberPlain,
      Se.Set Beam.panImageId panImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updatePayoutRegistrationOrderId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updatePayoutRegistrationOrderId payoutRegistrationOrderId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.payoutRegistrationOrderId payoutRegistrationOrderId, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateReferredByOperatorId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateReferredByOperatorId referredByOperatorId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.referredByOperatorId referredByOperatorId, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateRegistration :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateRegistration registeredAt fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.registeredAt registeredAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateTdsRate :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Double -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateTdsRate tdsRate fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.tdsRate tdsRate, Se.Set Beam.updatedAt _now] [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.FleetOwnerInformation.FleetOwnerInformation)
findByPrimaryKey fleetOwnerPersonId = do findOneWithKV [Se.And [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]]
