{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.Person where

import qualified Data.Text
import qualified Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Types.Version
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.Version
import qualified Lib.Yudhishthira.Tools.Utils
import qualified Storage.Beam.Person as Beam
import qualified Storage.Queries.Transformers.Person

instance FromTType' Beam.Person Domain.Types.Person.Person where
  fromTType' (Beam.PersonT {..}) = do
    backendConfigVersion' <- (mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> backendConfigVersion))
    clientBundleVersion' <- (mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientBundleVersion))
    clientConfigVersion' <- (mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientConfigVersion))
    clientSdkVersion' <- (mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientSdkVersion))
    driverTag' <- Lib.Yudhishthira.Tools.Utils.tagsNameValueExpiryFromTType driverTag
    merchantOperatingCityId' <- Storage.Queries.Transformers.Person.getMerchantOpCId merchantId merchantOperatingCityId
    pure $
      Just
        Domain.Types.Person.Person
          { acceptedPolicies = acceptedPolicies,
            alternateMobileNumber = EncryptedHashed <$> (Encrypted <$> alternateMobileNumberEncrypted) <*> alternateMobileNumberHash,
            backendAppVersion = backendAppVersion,
            backendConfigVersion = backendConfigVersion',
            callPushToken = callPushToken,
            clientBundleVersion = clientBundleVersion',
            clientConfigVersion = clientConfigVersion',
            clientDevice = (Kernel.Utils.Version.mkClientDevice clientOsType clientOsVersion clientModelName clientManufacturer),
            clientFeatures = clientFeatures,
            clientId = clientId,
            clientSdkVersion = clientSdkVersion',
            cloudType = cloudType,
            createdAt = createdAt,
            description = description,
            deviceToken = deviceToken,
            driverTag = driverTag',
            email = email,
            emailSource = emailSource,
            emailVerified = emailVerified,
            faceImageId = Kernel.Types.Id.Id <$> faceImageId,
            firstName = firstName,
            gender = gender,
            hometown = hometown,
            id = Kernel.Types.Id.Id id,
            identifier = identifier,
            identifierType = identifierType,
            isNew = isNew,
            language = language,
            languagesSpoken = languagesSpoken,
            lastName = lastName,
            maskedMobileDigits = maskedMobileDigits,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = merchantOperatingCityId',
            middleName = middleName,
            mobileCountryCode = mobileCountryCode,
            mobileNumber = EncryptedHashed <$> (Encrypted <$> mobileNumberEncrypted) <*> mobileNumberHash,
            nyClubConsent = nyClubConsent,
            onboardedFromDashboard = onboardedFromDashboard,
            operatorBadgeToken = operatorBadgeToken,
            passwordHash = passwordHash,
            qrImageId = Kernel.Types.Id.Id <$> qrImageId,
            reactBundleVersion = reactBundleVersion,
            registrationLat = registrationLat,
            registrationLon = registrationLon,
            role = role,
            totalEarnedCoins = totalEarnedCoins,
            updatedAt = updatedAt,
            useFakeOtp = useFakeOtp,
            usedCoins = usedCoins,
            whatsappNotificationEnrollStatus = whatsappNotificationEnrollStatus
          }

instance ToTType' Beam.Person Domain.Types.Person.Person where
  toTType' (Domain.Types.Person.Person {..}) = do
    Beam.PersonT
      { Beam.acceptedPolicies = acceptedPolicies,
        Beam.alternateMobileNumberEncrypted = ((alternateMobileNumber <&> unEncrypted . Kernel.External.Encryption.encrypted)),
        Beam.alternateMobileNumberHash = (alternateMobileNumber <&> Kernel.External.Encryption.hash),
        Beam.backendAppVersion = backendAppVersion,
        Beam.backendConfigVersion = fmap Kernel.Utils.Version.versionToText backendConfigVersion,
        Beam.callPushToken = callPushToken,
        Beam.clientBundleVersion = fmap Kernel.Utils.Version.versionToText clientBundleVersion,
        Beam.clientConfigVersion = fmap Kernel.Utils.Version.versionToText clientConfigVersion,
        Beam.clientManufacturer = (clientDevice >>= Kernel.Types.Version.deviceManufacturer),
        Beam.clientModelName = (clientDevice <&> Kernel.Types.Version.deviceModel),
        Beam.clientOsType = (clientDevice <&> Kernel.Types.Version.deviceType),
        Beam.clientOsVersion = (clientDevice <&> Kernel.Types.Version.deviceVersion),
        Beam.clientFeatures = clientFeatures,
        Beam.clientId = clientId,
        Beam.clientSdkVersion = fmap Kernel.Utils.Version.versionToText clientSdkVersion,
        Beam.cloudType = cloudType,
        Beam.createdAt = createdAt,
        Beam.description = description,
        Beam.deviceToken = deviceToken,
        Beam.driverTag = Lib.Yudhishthira.Tools.Utils.tagsNameValueExpiryToTType driverTag,
        Beam.email = email,
        Beam.emailSource = emailSource,
        Beam.emailVerified = emailVerified,
        Beam.faceImageId = Kernel.Types.Id.getId <$> faceImageId,
        Beam.firstName = firstName,
        Beam.gender = gender,
        Beam.hometown = hometown,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.identifier = identifier,
        Beam.identifierType = identifierType,
        Beam.isNew = isNew,
        Beam.language = language,
        Beam.languagesSpoken = languagesSpoken,
        Beam.lastName = lastName,
        Beam.maskedMobileDigits = maskedMobileDigits,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Just $ Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.middleName = middleName,
        Beam.mobileCountryCode = mobileCountryCode,
        Beam.mobileNumberEncrypted = ((mobileNumber <&> unEncrypted . Kernel.External.Encryption.encrypted)),
        Beam.mobileNumberHash = (mobileNumber <&> Kernel.External.Encryption.hash),
        Beam.nyClubConsent = nyClubConsent,
        Beam.onboardedFromDashboard = onboardedFromDashboard,
        Beam.operatorBadgeToken = operatorBadgeToken,
        Beam.passwordHash = passwordHash,
        Beam.qrImageId = Kernel.Types.Id.getId <$> qrImageId,
        Beam.reactBundleVersion = reactBundleVersion,
        Beam.registrationLat = registrationLat,
        Beam.registrationLon = registrationLon,
        Beam.role = role,
        Beam.totalEarnedCoins = totalEarnedCoins,
        Beam.updatedAt = updatedAt,
        Beam.useFakeOtp = useFakeOtp,
        Beam.usedCoins = usedCoins,
        Beam.whatsappNotificationEnrollStatus = whatsappNotificationEnrollStatus
      }
