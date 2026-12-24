{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.Person (module Storage.Queries.Person, module ReExport) where

import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import qualified Kernel.External.Whatsapp.Interface.Types
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Types.Version
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.Version
import qualified Lib.Yudhishthira.Tools.Utils
import qualified Sequelize as Se
import qualified Storage.Beam.Person as Beam
import Storage.Queries.PersonExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.Person.Person -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.Person.Person] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findAllByMerchantId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Merchant.Merchant -> [Domain.Types.Person.Role] -> m [Domain.Types.Person.Person]
findAllByMerchantId merchantId role = do findAllWithDb [Se.And [Se.Is Beam.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId), Se.Is Beam.role $ Se.In role]]

findAllByPersonIdsAndMerchantOpsCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Kernel.Types.Id.Id Domain.Types.Person.Person] ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.Person.Person]
findAllByPersonIdsAndMerchantOpsCityId id merchantOperatingCityId = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.id $ Se.In (Kernel.Types.Id.getId <$> id),
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ Kernel.Types.Id.getId merchantOperatingCityId)
        ]
    ]

findByEmailAndMerchant ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  m (Maybe Domain.Types.Person.Person)
findByEmailAndMerchant email merchantId = do findOneWithKV [Se.And [Se.Is Beam.email $ Se.Eq email, Se.Is Beam.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId)]]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.Person.Person)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByIdAndRoleAndMerchantId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.Person.Role ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  m (Maybe Domain.Types.Person.Person)
findByIdAndRoleAndMerchantId id role merchantId = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id),
          Se.Is Beam.role $ Se.Eq role,
          Se.Is Beam.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId)
        ]
    ]

findByIdentifierAndMerchant ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  m (Maybe Domain.Types.Person.Person)
findByIdentifierAndMerchant identifier merchantId = do findOneWithKV [Se.And [Se.Is Beam.identifier $ Se.Eq identifier, Se.Is Beam.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId)]]

setIsNewFalse :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
setIsNewFalse isNew id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.isNew isNew, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCallPushToken :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateCallPushToken callPushToken id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.callPushToken callPushToken, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateClientFeatures :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe [Kernel.Prelude.Text] -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateClientFeatures clientFeatures id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.clientFeatures clientFeatures, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateClientId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateClientId clientId id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.clientId clientId, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateName :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateName firstName id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.firstName firstName, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateNyClubConsent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateNyClubConsent nyClubConsent id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.nyClubConsent nyClubConsent, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTotalEarnedCoins :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateTotalEarnedCoins totalEarnedCoins id = do
  _now <- getCurrentTime
  updateWithKV [Se.Set Beam.totalEarnedCoins totalEarnedCoins, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateUsedCoins :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ()
updateUsedCoins usedCoins id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.usedCoins usedCoins, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateWhatsappNotificationEnrollStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.External.Whatsapp.Interface.Types.OptApiMethods ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  m ()
updateWhatsappNotificationEnrollStatus whatsappNotificationEnrollStatus id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.whatsappNotificationEnrollStatus whatsappNotificationEnrollStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.Person.Person)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.Person.Person -> m ()
updateByPrimaryKey (Domain.Types.Person.Person {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.acceptedPolicies acceptedPolicies,
      Se.Set Beam.alternateMobileNumberEncrypted (((alternateMobileNumber <&> unEncrypted . Kernel.External.Encryption.encrypted))),
      Se.Set Beam.alternateMobileNumberHash ((alternateMobileNumber <&> Kernel.External.Encryption.hash)),
      Se.Set Beam.backendAppVersion backendAppVersion,
      Se.Set Beam.backendConfigVersion (fmap Kernel.Utils.Version.versionToText backendConfigVersion),
      Se.Set Beam.callPushToken callPushToken,
      Se.Set Beam.clientBundleVersion (fmap Kernel.Utils.Version.versionToText clientBundleVersion),
      Se.Set Beam.clientConfigVersion (fmap Kernel.Utils.Version.versionToText clientConfigVersion),
      Se.Set Beam.clientManufacturer ((clientDevice >>= Kernel.Types.Version.deviceManufacturer)),
      Se.Set Beam.clientModelName ((clientDevice <&> Kernel.Types.Version.deviceModel)),
      Se.Set Beam.clientOsType ((clientDevice <&> Kernel.Types.Version.deviceType)),
      Se.Set Beam.clientOsVersion ((clientDevice <&> Kernel.Types.Version.deviceVersion)),
      Se.Set Beam.clientFeatures clientFeatures,
      Se.Set Beam.clientId clientId,
      Se.Set Beam.clientSdkVersion (fmap Kernel.Utils.Version.versionToText clientSdkVersion),
      Se.Set Beam.cloudType cloudType,
      Se.Set Beam.description description,
      Se.Set Beam.deviceToken deviceToken,
      Se.Set Beam.driverTag (Lib.Yudhishthira.Tools.Utils.tagsNameValueExpiryToTType driverTag),
      Se.Set Beam.email email,
      Se.Set Beam.emailSource emailSource,
      Se.Set Beam.emailVerified emailVerified,
      Se.Set Beam.faceImageId (Kernel.Types.Id.getId <$> faceImageId),
      Se.Set Beam.firstName firstName,
      Se.Set Beam.gender gender,
      Se.Set Beam.hometown hometown,
      Se.Set Beam.identifier identifier,
      Se.Set Beam.identifierType identifierType,
      Se.Set Beam.isNew isNew,
      Se.Set Beam.language language,
      Se.Set Beam.languagesSpoken languagesSpoken,
      Se.Set Beam.lastName lastName,
      Se.Set Beam.maskedMobileDigits maskedMobileDigits,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Just $ Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.middleName middleName,
      Se.Set Beam.mobileCountryCode mobileCountryCode,
      Se.Set Beam.mobileNumberEncrypted (((mobileNumber <&> unEncrypted . Kernel.External.Encryption.encrypted))),
      Se.Set Beam.mobileNumberHash ((mobileNumber <&> Kernel.External.Encryption.hash)),
      Se.Set Beam.nyClubConsent nyClubConsent,
      Se.Set Beam.onboardedFromDashboard onboardedFromDashboard,
      Se.Set Beam.operatorBadgeToken operatorBadgeToken,
      Se.Set Beam.passwordHash passwordHash,
      Se.Set Beam.qrImageId (Kernel.Types.Id.getId <$> qrImageId),
      Se.Set Beam.reactBundleVersion reactBundleVersion,
      Se.Set Beam.registrationLat registrationLat,
      Se.Set Beam.registrationLon registrationLon,
      Se.Set Beam.role role,
      Se.Set Beam.totalEarnedCoins totalEarnedCoins,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.useFakeOtp useFakeOtp,
      Se.Set Beam.usedCoins usedCoins,
      Se.Set Beam.whatsappNotificationEnrollStatus whatsappNotificationEnrollStatus
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
