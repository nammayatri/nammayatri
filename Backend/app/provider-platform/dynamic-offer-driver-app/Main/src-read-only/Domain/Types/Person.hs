{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.Person where

import qualified Dashboard.Common
import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Notification.FCM.Types
import qualified Kernel.External.Types
import qualified Kernel.External.Whatsapp.Interface.Types
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Types.Version
import qualified Kernel.Utils.TH
import qualified Lib.Yudhishthira.Types
import qualified Tools.Beam.UtilsTH

data PersonE e = Person
  { acceptedPolicies :: Kernel.Prelude.Maybe Dashboard.Common.AcceptedPolicies,
    alternateMobileNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    backendAppVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    backendConfigVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    callPushToken :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    clientBundleVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    clientConfigVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    clientDevice :: Kernel.Prelude.Maybe Kernel.Types.Version.Device,
    clientFeatures :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    clientId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    clientSdkVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    cloudType :: Kernel.Prelude.Maybe Kernel.Types.Version.CloudType,
    createdAt :: Kernel.Prelude.UTCTime,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    deviceToken :: Kernel.Prelude.Maybe Kernel.External.Notification.FCM.Types.FCMRecipientToken,
    driverTag :: Kernel.Prelude.Maybe [Lib.Yudhishthira.Types.TagNameValueExpiry],
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailSource :: Kernel.Prelude.Maybe Domain.Types.Person.EmailSource,
    emailVerified :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    faceImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    firstName :: Kernel.Prelude.Text,
    gender :: Domain.Types.Person.Gender,
    hometown :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    identifier :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    identifierType :: Domain.Types.Person.IdentifierType,
    isNew :: Kernel.Prelude.Bool,
    language :: Kernel.Prelude.Maybe Kernel.External.Types.Language,
    languagesSpoken :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    maskedMobileDigits :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    middleName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    nyClubConsent :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    onboardedFromDashboard :: Kernel.Prelude.Bool,
    operatorBadgeToken :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passwordHash :: Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash,
    qrImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    reactBundleVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    registrationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    registrationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    role :: Domain.Types.Person.Role,
    totalEarnedCoins :: Kernel.Prelude.Int,
    updatedAt :: Kernel.Prelude.UTCTime,
    useFakeOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    usedCoins :: Kernel.Prelude.Int,
    whatsappNotificationEnrollStatus :: Kernel.Prelude.Maybe Kernel.External.Whatsapp.Interface.Types.OptApiMethods
  }
  deriving (Generic)

type Person = PersonE ('AsEncrypted)

type DecryptedPerson = PersonE ('AsUnencrypted)

instance EncryptedItem Person where
  type Unencrypted Person = (DecryptedPerson, HashSalt)
  encryptItem (entity, salt) = do
    alternateMobileNumber_ <- encryptItem $ (,salt) <$> alternateMobileNumber entity
    mobileNumber_ <- encryptItem $ (,salt) <$> mobileNumber entity
    pure
      Person
        { acceptedPolicies = acceptedPolicies entity,
          alternateMobileNumber = alternateMobileNumber_,
          backendAppVersion = backendAppVersion entity,
          backendConfigVersion = backendConfigVersion entity,
          callPushToken = callPushToken entity,
          clientBundleVersion = clientBundleVersion entity,
          clientConfigVersion = clientConfigVersion entity,
          clientDevice = clientDevice entity,
          clientFeatures = clientFeatures entity,
          clientId = clientId entity,
          clientSdkVersion = clientSdkVersion entity,
          cloudType = cloudType entity,
          createdAt = createdAt entity,
          description = description entity,
          deviceToken = deviceToken entity,
          driverTag = driverTag entity,
          email = email entity,
          emailSource = emailSource entity,
          emailVerified = emailVerified entity,
          faceImageId = faceImageId entity,
          firstName = firstName entity,
          gender = gender entity,
          hometown = hometown entity,
          id = id entity,
          identifier = identifier entity,
          identifierType = identifierType entity,
          isNew = isNew entity,
          language = language entity,
          languagesSpoken = languagesSpoken entity,
          lastName = lastName entity,
          maskedMobileDigits = maskedMobileDigits entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          middleName = middleName entity,
          mobileCountryCode = mobileCountryCode entity,
          mobileNumber = mobileNumber_,
          nyClubConsent = nyClubConsent entity,
          onboardedFromDashboard = onboardedFromDashboard entity,
          operatorBadgeToken = operatorBadgeToken entity,
          passwordHash = passwordHash entity,
          qrImageId = qrImageId entity,
          reactBundleVersion = reactBundleVersion entity,
          registrationLat = registrationLat entity,
          registrationLon = registrationLon entity,
          role = role entity,
          totalEarnedCoins = totalEarnedCoins entity,
          updatedAt = updatedAt entity,
          useFakeOtp = useFakeOtp entity,
          usedCoins = usedCoins entity,
          whatsappNotificationEnrollStatus = whatsappNotificationEnrollStatus entity
        }
  decryptItem entity = do
    alternateMobileNumber_ <- fmap fst <$> decryptItem (alternateMobileNumber entity)
    mobileNumber_ <- fmap fst <$> decryptItem (mobileNumber entity)
    pure
      ( Person
          { acceptedPolicies = acceptedPolicies entity,
            alternateMobileNumber = alternateMobileNumber_,
            backendAppVersion = backendAppVersion entity,
            backendConfigVersion = backendConfigVersion entity,
            callPushToken = callPushToken entity,
            clientBundleVersion = clientBundleVersion entity,
            clientConfigVersion = clientConfigVersion entity,
            clientDevice = clientDevice entity,
            clientFeatures = clientFeatures entity,
            clientId = clientId entity,
            clientSdkVersion = clientSdkVersion entity,
            cloudType = cloudType entity,
            createdAt = createdAt entity,
            description = description entity,
            deviceToken = deviceToken entity,
            driverTag = driverTag entity,
            email = email entity,
            emailSource = emailSource entity,
            emailVerified = emailVerified entity,
            faceImageId = faceImageId entity,
            firstName = firstName entity,
            gender = gender entity,
            hometown = hometown entity,
            id = id entity,
            identifier = identifier entity,
            identifierType = identifierType entity,
            isNew = isNew entity,
            language = language entity,
            languagesSpoken = languagesSpoken entity,
            lastName = lastName entity,
            maskedMobileDigits = maskedMobileDigits entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            middleName = middleName entity,
            mobileCountryCode = mobileCountryCode entity,
            mobileNumber = mobileNumber_,
            nyClubConsent = nyClubConsent entity,
            onboardedFromDashboard = onboardedFromDashboard entity,
            operatorBadgeToken = operatorBadgeToken entity,
            passwordHash = passwordHash entity,
            qrImageId = qrImageId entity,
            reactBundleVersion = reactBundleVersion entity,
            registrationLat = registrationLat entity,
            registrationLon = registrationLon entity,
            role = role entity,
            totalEarnedCoins = totalEarnedCoins entity,
            updatedAt = updatedAt entity,
            useFakeOtp = useFakeOtp entity,
            usedCoins = usedCoins entity,
            whatsappNotificationEnrollStatus = whatsappNotificationEnrollStatus entity
          },
        ""
      )

instance EncryptedItem' Person where
  type UnencryptedItem Person = DecryptedPerson
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

type Driver = Person

data EmailSource
  = SOCIAL_GOOGLE
  | SOCIAL_APPLE
  | SOCIAL_APPLE_PRIVATE_RELAY
  | OTP
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), ToParamSchema)

data Gender
  = MALE
  | FEMALE
  | OTHER
  | UNKNOWN
  | PREFER_NOT_TO_SAY
  | NON_BINARY
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), ToParamSchema)

data IdentifierType
  = MOBILENUMBER
  | AADHAAR
  | EMAIL
  | GIMS_EMAIL_PASSWORD
  | GIMS_EMPLOYEE_ID_PASSWORD
  | NO_LOGIN
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), ToParamSchema)

data Role
  = DRIVER
  | ADMIN
  | FLEET_OWNER
  | FLEET_BUSINESS
  | OPERATOR
  | BUS_CONDUCTOR
  | BUS_DRIVER
  | PT_PROVIDER
  | CITIZEN
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList (''Role))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''Role))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList (''IdentifierType))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''IdentifierType))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList (''Gender))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''Gender))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList (''EmailSource))
