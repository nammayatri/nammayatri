{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.StudentPassDetails where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data StudentPassDetailsE e = StudentPassDetails
  { academicYearOfJoining :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    applicableRouteIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    communicationAddressDistrict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    communicationAddressVillage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    communicationPostalAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    currentStatusOfStudent :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailId :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    gender :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails,
    instituteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    instituteName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastFetchedAt :: Data.Time.UTCTime,
    lookupStatus :: Domain.Types.StudentPassDetails.StudentPassDetailsStatus,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    mobileNumber :: Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text,
    numberOfStages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routePairs :: [Domain.Types.StudentPassDetails.RoutePair],
    studentName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic)

type StudentPassDetails = StudentPassDetailsE 'AsEncrypted

type DecryptedStudentPassDetails = StudentPassDetailsE 'AsUnencrypted

instance EncryptedItem StudentPassDetails where
  type Unencrypted StudentPassDetails = (DecryptedStudentPassDetails, HashSalt)
  encryptItem (entity, salt) = do
    emailId_ <- encryptItem $ (,salt) <$> emailId entity
    mobileNumber_ <- encryptItem (mobileNumber entity, salt)
    pure
      StudentPassDetails
        { academicYearOfJoining = academicYearOfJoining entity,
          applicableRouteIds = applicableRouteIds entity,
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
          lookupStatus = lookupStatus entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          mobileNumber = mobileNumber_,
          numberOfStages = numberOfStages entity,
          personId = personId entity,
          routePairs = routePairs entity,
          studentName = studentName entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    emailId_ <- fmap fst <$> decryptItem (emailId entity)
    mobileNumber_ <- fst <$> decryptItem (mobileNumber entity)
    pure
      ( StudentPassDetails
          { academicYearOfJoining = academicYearOfJoining entity,
            applicableRouteIds = applicableRouteIds entity,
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
            lookupStatus = lookupStatus entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            mobileNumber = mobileNumber_,
            numberOfStages = numberOfStages entity,
            personId = personId entity,
            routePairs = routePairs entity,
            studentName = studentName entity,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' StudentPassDetails where
  type UnencryptedItem StudentPassDetails = DecryptedStudentPassDetails
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

data RoutePair = RoutePair
  { destLatLong :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    destStopId :: Kernel.Prelude.Text,
    destStopName :: Kernel.Prelude.Text,
    srcLatLong :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    srcStopId :: Kernel.Prelude.Text,
    srcStopName :: Kernel.Prelude.Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data StudentPassDetailsStatus
  = NOT_FOUND
  | FOUND
  | INELIGIBLE
  | LINKED
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''StudentPassDetailsStatus)

$(Kernel.Utils.TH.mkHttpInstancesForEnum ''StudentPassDetailsStatus)
