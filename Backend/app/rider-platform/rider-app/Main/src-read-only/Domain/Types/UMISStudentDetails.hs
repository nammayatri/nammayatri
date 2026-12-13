{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.UMISStudentDetails where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data UMISStudentDetailsE e = UMISStudentDetails
  { academicYearOfJoining :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    communicationAddressDistrict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    communicationAddressVillage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    communicationPostalAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    currentStatusOfStudent :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailId :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    gender :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails,
    instituteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    instituteName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastFetchedAt :: Data.Time.UTCTime,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    recordHash :: Kernel.External.Encryption.DbHash,
    studentName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic)

type UMISStudentDetails = UMISStudentDetailsE ('AsEncrypted)

type DecryptedUMISStudentDetails = UMISStudentDetailsE ('AsUnencrypted)

instance EncryptedItem UMISStudentDetails where
  type Unencrypted UMISStudentDetails = (DecryptedUMISStudentDetails, HashSalt)
  encryptItem (entity, salt) = do
    emailId_ <- encryptItem $ (,salt) <$> emailId entity
    pure
      UMISStudentDetails
        { academicYearOfJoining = academicYearOfJoining entity,
          communicationAddressDistrict = communicationAddressDistrict entity,
          communicationAddressVillage = communicationAddressVillage entity,
          communicationPostalAddress = communicationPostalAddress entity,
          createdAt = createdAt entity,
          currentStatusOfStudent = currentStatusOfStudent entity,
          emailId = emailId_,
          gender = gender entity,
          id = id entity,
          instituteId = instituteId entity,
          instituteName = instituteName entity,
          lastFetchedAt = lastFetchedAt entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          recordHash = recordHash entity,
          studentName = studentName entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    emailId_ <- fmap fst <$> decryptItem (emailId entity)
    pure
      ( UMISStudentDetails
          { academicYearOfJoining = academicYearOfJoining entity,
            communicationAddressDistrict = communicationAddressDistrict entity,
            communicationAddressVillage = communicationAddressVillage entity,
            communicationPostalAddress = communicationPostalAddress entity,
            createdAt = createdAt entity,
            currentStatusOfStudent = currentStatusOfStudent entity,
            emailId = emailId_,
            gender = gender entity,
            id = id entity,
            instituteId = instituteId entity,
            instituteName = instituteName entity,
            lastFetchedAt = lastFetchedAt entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            recordHash = recordHash entity,
            studentName = studentName entity,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' UMISStudentDetails where
  type UnencryptedItem UMISStudentDetails = DecryptedUMISStudentDetails
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst
