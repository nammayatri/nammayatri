module Storage.Queries.PersonExtra where

import Control.Applicative ((<|>))
import qualified Dashboard.Common as Common
import qualified Data.Time as T
import Domain.Action.UI.Person
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.Merchant as Fields
import qualified Domain.Types.MerchantConfig as DMC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.External.Maps (Language)
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Queries.CustomerBlockTransactions as QCBT
import Storage.Queries.OrphanInstances.Person ()

-- Extra code goes here --

updateAcceptedPolicies :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Maybe Common.AcceptedPolicies -> m ()
updateAcceptedPolicies (Id personId) acceptedPolicies = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.acceptedPolicies acceptedPolicies,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateCommsConsent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Bool -> m ()
updateCommsConsent (Id personId) commsConsent = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.commsConsent (Just commsConsent),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

findByPId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe Domain.Types.Person.Person))
findByPId (Kernel.Types.Id.Id id) = do findOneWithKV [Se.Is BeamP.id $ Se.Eq id]

-- | At most two rows, in no particular order: enough to tell whether a device is shared.
-- Unordered on purpose: shared device ids (e.g. phone model names) match thousands of rows,
-- and an ORDER BY would make the database read all of them just to return two.
findUpToTwoByDeviceIdAndMerchantId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> Id Merchant -> m [Person]
findUpToTwoByDeviceIdAndMerchantId deviceId (Id merchantId) =
  findAllWithOptionsKV'
    [Se.And [Se.Is BeamP.deviceId $ Se.Eq (Just deviceId), Se.Is BeamP.merchantId $ Se.Eq merchantId]]
    (Just 2)
    Nothing

findAllByPersonIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [Person]
findAllByPersonIds ids = findAllWithDb [Se.Is BeamP.id $ Se.In ids]

findAllByPersonIdsAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> [Text] -> m [Person]
findAllByPersonIdsAndMerchantId (Id merchantId) ids = findAllWithDb [Se.And [Se.Is BeamP.id $ Se.In ids, Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findPersonIdsByPhoneNumber :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> m [Person]
findPersonIdsByPhoneNumber phoneNumbers = do
  phoneNumbersHashes <- mapM getDbHash phoneNumbers
  let mbhashes = Just <$> phoneNumbersHashes
  findAllWithDb [Se.Is BeamP.mobileNumberHash $ Se.In mbhashes]

findPersonIdsByPhoneNumberAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Merchant -> [Text] -> m [Person]
findPersonIdsByPhoneNumberAndMerchantId (Id merchantId) phoneNumbers = do
  phoneNumbersHashes <- mapM getDbHash phoneNumbers
  let mbhashes = Just <$> phoneNumbersHashes
  findAllWithDb [Se.And [Se.Is BeamP.mobileNumberHash $ Se.In mbhashes, Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findByEmailAndMerchantId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) => Id Merchant -> Text -> m (Maybe Person)
findByEmailAndMerchantId (Id merchantId) email_ = do
  emailDbHash <- getDbHash email_
  findOneWithKV [Se.And [Se.Is BeamP.emailHash $ Se.Eq (Just emailDbHash), Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findByMobileNumberAndMerchantId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> DbHash -> Id Merchant -> m (Maybe Person)
findByMobileNumberAndMerchantId countryCode mobileNumberHash (Id merchantId) = findOneWithKV [Se.And [Se.Is BeamP.mobileCountryCode $ Se.Eq (Just countryCode), Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash), Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findByRoleAndMobileNumberAndMerchantId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Role -> Text -> DbHash -> Id Merchant -> m (Maybe Person)
findByRoleAndMobileNumberAndMerchantId role_ countryCode mobileNumberHash (Id merchantId) = findOneWithKV [Se.And [Se.Is BeamP.role $ Se.Eq role_, Se.Is BeamP.mobileCountryCode $ Se.Eq (Just countryCode), Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash), Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findAllByRoleAndMobileNumber :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Role -> Text -> DbHash -> m [Person]
findAllByRoleAndMobileNumber role_ countryCode mobileNumberHash = findAllWithKV [Se.And [Se.Is BeamP.role $ Se.Eq role_, Se.Is BeamP.mobileCountryCode $ Se.Eq (Just countryCode), Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash)]]

findByMobileNumberHashAndCountryCode :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> DbHash -> m (Maybe Person)
findByMobileNumberHashAndCountryCode countryCode mobileNumberHash =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq (Just countryCode),
          Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash)
        ]
    ]
    (Se.Desc BeamP.id)
    (Just 1)
    Nothing
    <&> listToMaybe

findByMobileNumberAndMerchantAndRole :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DbHash -> Id Merchant -> [Role] -> m (Maybe Person)
findByMobileNumberAndMerchantAndRole mobileNumberHash (Id merchantId) role = findOneWithKV [Se.And [Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash), Se.Is BeamP.merchantId $ Se.Eq merchantId, Se.Is BeamP.role $ Se.In role]]

updateImeiNumber ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField 'AsEncrypted Kernel.Prelude.Text) -> Kernel.Types.Id.Id Domain.Types.Person.Person -> m ())
updateImeiNumber imeiNumber id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.imeiNumberEncrypted (imeiNumber <&> unEncrypted . (.encrypted)),
      Se.Set BeamP.imeiNumberHash (imeiNumber <&> (.hash)),
      Se.Set BeamP.updatedAt _now
    ]
    [Se.Is BeamP.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateMobileNumberByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Kernel.External.Encryption.EncryptedHashedField 'AsEncrypted Text -> DbHash -> Text -> m ()
updateMobileNumberByPersonId (Id personId) encMobile mobileNumberHash mobileCountryCode = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.mobileNumberEncrypted (Just $ unEncrypted (encMobile.encrypted)),
      Se.Set BeamP.mobileNumberHash (Just mobileNumberHash),
      Se.Set BeamP.mobileCountryCode (Just mobileCountryCode)
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateEmailByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Kernel.External.Encryption.EncryptedHashedField 'AsEncrypted Text -> m ()
updateEmailByPersonId (Id personId) encEmail = do
  now <- getCurrentTime
  let encVal = unEncrypted (encEmail.encrypted)
      emailHash = encEmail.hash
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.emailEncrypted (Just encVal),
      Se.Set BeamP.emailHash (Just emailHash),
      Se.Set BeamP.emailVerified (Just False),
      Se.Set BeamP.emailSource Nothing
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateVerifiedEmail :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Kernel.External.Encryption.EncryptedHashedField 'AsEncrypted Text -> EmailSource -> m ()
updateVerifiedEmail (Id personId) encEmail emailSource = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.emailEncrypted (Just $ unEncrypted encEmail.encrypted),
      Se.Set BeamP.emailHash (Just encEmail.hash),
      Se.Set BeamP.emailVerified (Just True),
      Se.Set BeamP.emailSource (Just emailSource)
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

clearEmail :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> m ()
clearEmail (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.emailEncrypted Nothing,
      Se.Set BeamP.emailHash Nothing,
      Se.Set BeamP.emailVerified Nothing,
      Se.Set BeamP.emailSource Nothing
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updatePersonVersions :: (MonadFlow m, EsqDBFlow m r) => Person -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Device -> Text -> Maybe Text -> Maybe CloudType -> m ()
updatePersonVersions person mbBundleVersion mbClientVersion mbClientConfigVersion mbDevice deploymentVersion mbRnVersion mbCloudType =
  when
    ((isJust mbBundleVersion || isJust mbClientVersion || isJust mbDevice || isJust mbClientConfigVersion || isJust mbCloudType) && (person.clientBundleVersion /= mbBundleVersion || person.clientSdkVersion /= mbClientVersion || person.clientConfigVersion /= mbClientConfigVersion || person.clientDevice /= mbDevice || person.backendAppVersion /= Just deploymentVersion || person.cloudType /= mbCloudType))
    do
      now <- getCurrentTime
      updateOneWithKV
        [ Se.Set BeamP.updatedAt now,
          Se.Set BeamP.clientSdkVersion (versionToText <$> (mbClientVersion <|> person.clientSdkVersion)),
          Se.Set BeamP.clientBundleVersion (versionToText <$> (mbBundleVersion <|> person.clientBundleVersion)),
          Se.Set BeamP.clientConfigVersion (versionToText <$> mbClientConfigVersion),
          Se.Set BeamP.clientOsType ((.deviceType) <$> mbDevice),
          Se.Set BeamP.clientOsVersion ((.deviceVersion) <$> mbDevice),
          Se.Set BeamP.clientModelName ((.deviceModel) <$> mbDevice),
          Se.Set BeamP.clientManufacturer ((.deviceManufacturer) =<< mbDevice),
          Se.Set BeamP.backendAppVersion (Just deploymentVersion),
          Se.Set BeamP.clientReactNativeVersion mbRnVersion,
          Se.Set BeamP.cloudType mbCloudType
        ]
        [Se.Is BeamP.id (Se.Eq (getId (person.id)))]

updatePersonalInfo ::
  (MonadFlow m, EsqDBFlow m r, EncFlow m r) =>
  Id Person ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe (EncryptedHashed Text) ->
  Maybe (EncryptedHashed Text) ->
  Maybe Text ->
  Maybe Text ->
  Maybe Language ->
  Maybe Gender ->
  Maybe Text ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Device ->
  Text ->
  Maybe Bool ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Double ->
  Maybe Double ->
  Maybe Double ->
  Maybe Double ->
  Person ->
  Maybe Text ->
  Maybe (Encrypted Text) ->
  Maybe Text ->
  Maybe CloudType ->
  m ()
updatePersonalInfo (Id personId) mbFirstName mbMiddleName mbLastName mbEncEmail mbEncBusinessEmail mbDeviceToken mbNotificationToken mbLanguage mbGender mbRnVersion mbClientVersion mbBundleVersion mbClientConfigVersion mbDevice deploymentVersion enableOtpLessRide mbDeviceId mbAndroidId mbDateOfBirth mbProfilePicture mbVerificationChannel mbRegLat mbRegLon mbLatestLat mbLatestLon person mbLiveActivityToken mbMobileNumberEncrypted mbMobileCountryCode mbCloudType = do
  now <- getCurrentTime
  mobileNumberHash <- case mbMobileNumberEncrypted of
    Just encMobile -> do
      mobileNumber <- decrypt encMobile
      Just <$> getDbHash mobileNumber
    Nothing -> pure Nothing
  let mbEmailEncrypted = mbEncEmail <&> unEncrypted . (.encrypted)
  let mbEmailHash = mbEncEmail <&> (.hash)
  let mbBusinessEmailEncrypted = mbEncBusinessEmail <&> unEncrypted . (.encrypted)
  let mbBusinessEmailHash = mbEncBusinessEmail <&> (.hash)

  -- Check if business email is being changed - if yes, reset verification flag
  let isBusinessEmailChanging = case (mbEncBusinessEmail, person.businessEmail) of
        (Just newEmail, Just oldEmail) -> newEmail.hash /= oldEmail.hash
        (Just _, Nothing) -> True -- New business email being added
        _ -> False
      isEmailChanging = case (mbEncEmail, person.email) of
        (Just newEmail, Just oldEmail) -> newEmail.hash /= oldEmail.hash
        (Just _, Nothing) -> True
        _ -> False

  updateOneWithKV
    ( [Se.Set BeamP.updatedAt now]
        <> [Se.Set BeamP.firstName mbFirstName | isJust mbFirstName]
        <> [Se.Set BeamP.middleName mbMiddleName | isJust mbMiddleName]
        <> [Se.Set BeamP.lastName mbLastName | isJust mbLastName]
        <> [Se.Set BeamP.emailEncrypted mbEmailEncrypted | isJust mbEmailEncrypted]
        <> [Se.Set BeamP.emailHash mbEmailHash | isJust mbEmailHash]
        <> [Se.Set BeamP.emailVerified (Just False) | isEmailChanging]
        <> [Se.Set BeamP.emailSource Nothing | isEmailChanging]
        <> [Se.Set BeamP.deviceToken mbDeviceToken | isJust mbDeviceToken]
        <> [Se.Set BeamP.notificationToken mbNotificationToken | isJust mbNotificationToken]
        <> [Se.Set BeamP.language mbLanguage | isJust mbLanguage]
        <> [Se.Set BeamP.gender (fromJust mbGender) | isJust mbGender]
        <> [Se.Set BeamP.clientReactNativeVersion mbRnVersion | isJust mbRnVersion]
        <> [Se.Set BeamP.businessEmailEncrypted mbBusinessEmailEncrypted | isJust mbBusinessEmailEncrypted]
        <> [Se.Set BeamP.businessEmailHash mbBusinessEmailHash | isJust mbBusinessEmailHash]
        <> [Se.Set BeamP.businessProfileVerified (Just False) | isBusinessEmailChanging] -- Reset verification flag when business email changes
        <> [Se.Set BeamP.clientSdkVersion (versionToText <$> mbClientVersion) | isJust mbClientVersion]
        <> [Se.Set BeamP.clientBundleVersion (versionToText <$> mbBundleVersion) | isJust mbBundleVersion]
        <> [Se.Set BeamP.clientConfigVersion (versionToText <$> mbClientConfigVersion) | isJust mbClientConfigVersion]
        <> [Se.Set BeamP.clientOsType ((.deviceType) <$> mbDevice) | isJust mbDevice]
        <> [Se.Set BeamP.clientOsVersion ((.deviceVersion) <$> mbDevice) | isJust mbDevice]
        <> [Se.Set BeamP.clientModelName ((.deviceModel) <$> mbDevice) | isNothing person.clientDevice && isJust mbDevice]
        <> [Se.Set BeamP.clientManufacturer ((.deviceManufacturer) =<< mbDevice) | (isNothing $ (.deviceManufacturer) =<< person.clientDevice) && isJust mbDevice]
        <> [Se.Set BeamP.backendAppVersion (Just deploymentVersion)]
        <> [Se.Set BeamP.enableOtpLessRide enableOtpLessRide | isJust enableOtpLessRide]
        <> [Se.Set BeamP.deviceId mbDeviceId | isJust mbDeviceId]
        <> [Se.Set BeamP.androidId mbAndroidId | isJust mbAndroidId]
        <> [Se.Set BeamP.dateOfBirth mbDateOfBirth | isJust mbDateOfBirth]
        <> [Se.Set BeamP.profilePicture mbProfilePicture | isJust mbProfilePicture]
        <> [Se.Set BeamP.verificationChannel mbVerificationChannel | isJust mbVerificationChannel]
        <> [Se.Set BeamP.registrationLat mbRegLat | isJust mbRegLat]
        <> [Se.Set BeamP.registrationLon mbRegLon | isJust mbRegLon]
        <> [Se.Set BeamP.latestLat mbLatestLat | isJust mbLatestLat]
        <> [Se.Set BeamP.latestLon mbLatestLon | isJust mbLatestLon]
        <> [Se.Set BeamP.liveActivityToken mbLiveActivityToken | isJust mbLiveActivityToken]
        <> [Se.Set BeamP.mobileNumberEncrypted (Just $ unEncrypted encMobile) | Just encMobile <- [mbMobileNumberEncrypted]]
        <> [Se.Set BeamP.mobileNumberHash mobileNumberHash | isJust mobileNumberHash]
        <> [Se.Set BeamP.mobileCountryCode mbMobileCountryCode | isJust mbMobileCountryCode]
        <> [Se.Set BeamP.cloudType mbCloudType | isJust mbCloudType]
    )
    [Se.Is BeamP.id (Se.Eq personId)]

updateRefCode :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m ()
updateRefCode (Id personId) refCode = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamP.updatedAt now]
        <> [Se.Set BeamP.referralCode (Just refCode)]
        <> [Se.Set BeamP.referredAt (Just now)]
    )
    [Se.Is BeamP.id (Se.Eq personId)]

updateAndroidIdAndDeviceId :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Maybe Text -> Maybe Text -> m ()
updateAndroidIdAndDeviceId (Id personId) mbAndroidId mbDeviceId =
  case (mbAndroidId, mbDeviceId) of
    (Nothing, Nothing) -> pure ()
    _ -> do
      now <- getCurrentTime
      updateOneWithKV
        ( [Se.Set BeamP.updatedAt now]
            <> [Se.Set BeamP.deviceId mbDeviceId | isJust mbDeviceId]
            <> [Se.Set BeamP.androidId mbAndroidId | isJust mbAndroidId]
        )
        [Se.Is BeamP.id (Se.Eq personId)]

updateFirstAndLastName :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe Text -> Maybe Text -> Id Person -> m ()
updateFirstAndLastName firstName lastName (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.firstName firstName,
      Se.Set BeamP.lastName lastName,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

findBlockedByDeviceToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) => Maybe Text -> m [Person]
findBlockedByDeviceToken Nothing = return [] -- return empty array in case device token is Nothing (WARNING: DON'T REMOVE IT)
findBlockedByDeviceToken deviceToken = findAllWithKV [Se.And [Se.Is BeamP.deviceToken (Se.Eq deviceToken), Se.Is BeamP.blocked (Se.Eq True)]]

-- | Appends an immutable row to customer_block_transactions for every block/unblock event,
-- mirroring the driver's driver_block_transactions audit trail.
logCustomerBlockTransaction ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Person ->
  DCBT.ActionType ->
  DCBT.BlockedBy ->
  Maybe Text -> -- blockReason
  Maybe Text -> -- requestorId (dashboard user name for dashboard actions)
  Maybe (Id Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  Maybe Int -> -- blockTimeInHours (suspension duration, when known)
  Maybe UTCTime -> -- blockLiftTime
  m ()
logCustomerBlockTransaction customerId actionType blockedBy blockReason requestorId merchantId merchantOperatingCityId blockTimeInHours blockLiftTime = do
  now <- getCurrentTime
  newId <- generateGUID
  QCBT.create $
    DCBT.CustomerBlockTransactions
      { id = newId,
        customerId = customerId,
        actionType = Just actionType,
        blockedBy = blockedBy,
        blockReason = blockReason,
        reasonCode = Nothing,
        blockTimeInHours = blockTimeInHours,
        reportedAt = now,
        blockLiftTime = blockLiftTime,
        requestorId = requestorId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

updatingEnabledAndBlockedState :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Maybe (Id DMC.MerchantConfig) -> Bool -> Maybe Text -> DCBT.BlockedBy -> Maybe Text -> m ()
updatingEnabledAndBlockedState (Id personId) blockedByRule isBlocked blockedReason blockedBy requestorId = do
  person <- findByPId (Id personId)
  case person of
    Nothing -> pure ()
    Just customerP -> do
      now <- getCurrentTime
      updateOneWithKV
        ( [ Se.Set BeamP.enabled (not isBlocked),
            Se.Set BeamP.blocked isBlocked,
            Se.Set BeamP.blockedByRuleId $ getId <$> blockedByRule,
            Se.Set BeamP.blockedReason blockedReason,
            Se.Set BeamP.updatedAt now,
            -- Clear any stale temporary-block deadline so an expired blockedUntil can't later
            -- auto-lift a subsequent permanent/dashboard block (mirrors driver's blockExpiryTime reset).
            Se.Set BeamP.blockedUntil Nothing,
            Se.Set BeamP.blockedCount $
              if isBlocked
                then Just $ (fromMaybe 0 customerP.blockedCount) + 1
                else customerP.blockedCount
          ]
            <> [Se.Set BeamP.blockedAt (Just $ T.utcToLocalTime T.utc now) | isBlocked]
        )
        [Se.Is BeamP.id (Se.Eq personId)]
      -- Append an audit row for every block/unblock action (incl. re-blocks with a new reason),
      -- mirroring the driver ledger which records each call unconditionally.
      logCustomerBlockTransaction (Id personId) (if isBlocked then DCBT.BLOCK else DCBT.UNBLOCK) blockedBy blockedReason requestorId (Just customerP.merchantId) (Just customerP.merchantOperatingCityId) Nothing Nothing

unblockIfExpired :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m ()
unblockIfExpired (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.enabled True,
      Se.Set BeamP.blocked False,
      Se.Set BeamP.blockedReason Nothing,
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id (Se.Eq personId),
      Se.Is BeamP.blocked (Se.Eq True),
      Se.Is BeamP.blockedUntil (Se.LessThan (Just now))
    ]

updatingAuthEnabledAndBlockedState :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Maybe (Id DMC.MerchantConfig) -> Maybe Bool -> Maybe UTCTime -> m ()
updatingAuthEnabledAndBlockedState (Id personId) blockedByRule isAuthBlocked blockedUntil = do
  person <- findByPId (Id personId)
  case person of
    Nothing -> pure ()
    Just driverP -> do
      now <- getCurrentTime
      let authBlocked = fromMaybe False isAuthBlocked
      updateOneWithKV
        ( [ Se.Set BeamP.enabled (not authBlocked),
            Se.Set BeamP.authBlocked isAuthBlocked,
            Se.Set BeamP.blockedByRuleId $ getId <$> blockedByRule,
            Se.Set BeamP.updatedAt now,
            Se.Set BeamP.blockedUntil blockedUntil,
            Se.Set BeamP.blockedCount $
              if fromMaybe False isAuthBlocked
                then Just $ (fromMaybe 0 driverP.blockedCount) + 1
                else driverP.blockedCount
          ]
            <> [Se.Set BeamP.blockedAt (Just $ T.utcToLocalTime T.utc now) | authBlocked]
        )
        [Se.Is BeamP.id (Se.Eq personId)]

updatingBlockedStateWithUntil :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Maybe (Id DMC.MerchantConfig) -> Bool -> Maybe UTCTime -> DCBT.BlockedBy -> Maybe Text -> m ()
updatingBlockedStateWithUntil (Id personId) blockedByRule isBlocked blockedUntil blockedBy requestorId = do
  person <- findByPId (Id personId)
  case person of
    Nothing -> pure ()
    Just customerP -> do
      now <- getCurrentTime
      updateOneWithKV
        ( [ Se.Set BeamP.enabled (not isBlocked),
            Se.Set BeamP.blocked isBlocked,
            Se.Set BeamP.blockedByRuleId $ getId <$> blockedByRule,
            Se.Set BeamP.updatedAt now,
            Se.Set BeamP.blockedUntil blockedUntil,
            Se.Set BeamP.blockedCount $
              if isBlocked
                then Just $ (fromMaybe 0 customerP.blockedCount) + 1
                else customerP.blockedCount
          ]
            <> [Se.Set BeamP.blockedAt (Just $ T.utcToLocalTime T.utc now) | isBlocked]
        )
        [Se.Is BeamP.id (Se.Eq personId)]
      -- Derive the suspension duration (hours) from blockedUntil so the audit column is populated.
      let blockTimeInHours = (\untilT -> round (realToFrac (T.diffUTCTime untilT now) / 3600 :: Double)) <$> blockedUntil
      logCustomerBlockTransaction (Id personId) (if isBlocked then DCBT.BLOCK else DCBT.UNBLOCK) blockedBy Nothing requestorId (Just customerP.merchantId) (Just customerP.merchantOperatingCityId) blockTimeInHours blockedUntil

findAllCustomers :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> Int -> Int -> Maybe Bool -> Maybe Bool -> Maybe DbHash -> Maybe Text -> Maybe (Id Person) -> m [Person]
findAllCustomers merchant moCity limitVal offsetVal mbEnabled mbBlocked mbSearchPhoneDBHash mbCountryCode mbPersonId = do
  findAllWithOptionsDb
    [ Se.And
        ( [ Se.Is BeamP.merchantId (Se.Eq (getId merchant.id)),
            Se.Is BeamP.role (Se.Eq USER)
          ]
            <> [Se.Is BeamP.enabled $ Se.Eq (fromJust mbEnabled) | isJust mbEnabled]
            <> [Se.Is BeamP.blocked $ Se.Eq (fromJust mbBlocked) | isJust mbBlocked]
            <> ([Se.Is BeamP.mobileNumberHash $ Se.Eq mbSearchPhoneDBHash | isJust mbSearchPhoneDBHash])
            <> ([Se.Is BeamP.mobileCountryCode $ Se.Eq mbCountryCode | isJust mbCountryCode])
            <> [ Se.Or
                   ( [Se.Is BeamP.merchantOperatingCityId $ Se.Eq $ Just (getId moCity.id)]
                       <> [Se.Is BeamP.merchantOperatingCityId $ Se.Eq Nothing | moCity.city == merchant.defaultCity]
                   )
               ]
            <> [Se.Is BeamP.id $ Se.Eq (getId $ fromJust mbPersonId) | isJust mbPersonId]
        )
    ]
    (Se.Asc BeamP.firstName)
    (Just limitVal)
    (Just offsetVal)

findCityInfoById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe PersonCityInformation)
findCityInfoById personId = do
  person <- findByPId personId
  case person of
    Nothing -> pure Nothing
    Just Person {id = pid, currentCity = city, merchantOperatingCityId = mocId, customerNammaTags = tags} ->
      pure $ Just $ PersonCityInformation {personId = pid, currentCity = city, merchantOperatingCityId = mocId, customerNammaTags = tags}

updateEmergencyInfo ::
  (MonadFlow m, EsqDBFlow m r) =>
  Id Person ->
  Maybe Bool ->
  Maybe RideShareOptions ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  m ()
updateEmergencyInfo (Id personId) shareEmergencyContacts shareTripWithEmergencyContactOption nightSafetyChecks hasCompletedSafetySetup informPoliceSosFlag = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamP.updatedAt now]
        <> [Se.Set BeamP.shareEmergencyContacts (fromJust shareEmergencyContacts) | isJust shareEmergencyContacts]
        <> [Se.Set BeamP.shareTripWithEmergencyContactOption shareTripWithEmergencyContactOption | isJust shareTripWithEmergencyContactOption]
        <> [Se.Set BeamP.nightSafetyChecks (fromJust nightSafetyChecks) | isJust nightSafetyChecks]
        <> [Se.Set BeamP.hasCompletedSafetySetup (fromJust hasCompletedSafetySetup) | isJust hasCompletedSafetySetup]
        <> [Se.Set BeamP.informPoliceSos informPoliceSosFlag | isJust informPoliceSosFlag]
    )
    [Se.Is BeamP.id (Se.Eq personId)]

updateSafetyCenterBlockingCounter :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Maybe Int -> Maybe UTCTime -> m ()
updateSafetyCenterBlockingCounter personId counter mbDate = do
  now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set BeamP.updatedAt now,
        Se.Set BeamP.safetyCenterDisabledOnDate mbDate
      ]
        <> [Se.Set BeamP.falseSafetyAlarmCount counter | isJust counter]
    )
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

updateCityInfoById :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Context.City -> Id DMOC.MerchantOperatingCity -> m ()
updateCityInfoById (Id personId) currentCity (Id merchantOperatingCityId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.currentCity (Just currentCity),
      Se.Set BeamP.merchantOperatingCityId (Just merchantOperatingCityId),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateHasTakenValidRide :: (MonadFlow m, EsqDBFlow m r) => Id Person -> m ()
updateHasTakenValidRide (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.hasTakenValidRide True,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateHasPassTill :: (MonadFlow m, EsqDBFlow m r) => Id Person -> T.Day -> m ()
updateHasPassTill (Id personId) hasPassTill = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.hasPassTill (Just hasPassTill),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id (Se.Eq personId),
      Se.Is BeamP.hasPassTill (Se.LessThan (Just hasPassTill))
    ]

setHasPassTillIfUnset :: (MonadFlow m, EsqDBFlow m r) => Id Person -> T.Day -> m ()
setHasPassTillIfUnset (Id personId) hasPassTill = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.hasPassTill (Just hasPassTill),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id (Se.Eq personId),
      Se.Is BeamP.hasPassTill (Se.Eq Nothing)
    ]

updateReferredByCustomer :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m () -- TODO: move this once DSL Bug Fixed
updateReferredByCustomer personId referredByPersonId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.referredByCustomer (Just referredByPersonId),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

updateReferralFlaggedAsDriver :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Bool -> m ()
updateReferralFlaggedAsDriver personId flaggedAsDriver = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.referralFlaggedAsDriver (Just flaggedAsDriver),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

updateCustomerReferralCode :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Text -> m () -- TODO: move this once DSL Bug Fixed
updateCustomerReferralCode personId refferalCode = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.customerReferralCode (Just refferalCode),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

findAllByIds :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Id Person] -> m [Person]
findAllByIds personIds = findAllWithKV [Se.Is BeamP.id $ Se.In (getId <$> personIds)]

clearDeviceTokenByPersonId :: (MonadFlow m, EsqDBFlow m r) => Id Person -> m ()
clearDeviceTokenByPersonId personId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.deviceToken Nothing,
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

updateTotalRidesCount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Maybe Int -> m ()
updateTotalRidesCount personId totalRidesCount = do
  whenJust totalRidesCount \totalRidesCount' -> do
    now <- getCurrentTime
    updateOneWithKV
      [ Se.Set BeamP.totalRidesCount (Just totalRidesCount'),
        Se.Set BeamP.updatedAt now
      ]
      [Se.Is BeamP.id (Se.Eq (getId personId))]

-- one write for both ride counters; a Nothing count is left unchanged
updateTotalRidesCounts :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Maybe Int -> Maybe Int -> m ()
updateTotalRidesCounts personId mbTotalRidesCount mbTotalValidRidesCount = do
  now <- getCurrentTime
  let counts =
        catMaybes
          [ Se.Set BeamP.totalRidesCount . Just <$> mbTotalRidesCount,
            Se.Set BeamP.totalValidRidesCount . Just <$> mbTotalValidRidesCount
          ]
  unless (null counts) $
    updateOneWithKV
      (counts <> [Se.Set BeamP.updatedAt now])
      [Se.Is BeamP.id (Se.Eq (getId personId))]

updatePersonComments :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Maybe [Text] -> m ()
updatePersonComments personId comments = do
  whenJust comments \comments' -> do
    now <- getCurrentTime
    updateOneWithKV
      [ Se.Set BeamP.comments (Just comments'),
        Se.Set BeamP.updatedAt now
      ]
      [Se.Is BeamP.id (Se.Eq (getId personId))]

updateBusinessProfileVerified :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Bool -> m ()
updateBusinessProfileVerified personId isVerified = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.businessProfileVerified (Just isVerified),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq (getId personId))]
