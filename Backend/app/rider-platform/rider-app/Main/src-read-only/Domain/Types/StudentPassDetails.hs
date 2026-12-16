{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.StudentPassDetails where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.UMISStudentDetails
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data StudentPassDetailsE e = StudentPassDetails
  { applicableRouteIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    createdAt :: Data.Time.UTCTime,
    id :: Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails,
    lookupStatus :: Domain.Types.StudentPassDetails.StudentPassDetailsStatus,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    mobileNumber :: Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text,
    numberOfStages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routePairs :: [Domain.Types.StudentPassDetails.RoutePair],
    umisStudentDetailsId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.UMISStudentDetails.UMISStudentDetails),
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic)

type StudentPassDetails = StudentPassDetailsE 'AsEncrypted

type DecryptedStudentPassDetails = StudentPassDetailsE 'AsUnencrypted

instance EncryptedItem StudentPassDetails where
  type Unencrypted StudentPassDetails = (DecryptedStudentPassDetails, HashSalt)
  encryptItem (entity, salt) = do
    mobileNumber_ <- encryptItem (mobileNumber entity, salt)
    pure
      StudentPassDetails
        { applicableRouteIds = applicableRouteIds entity,
          createdAt = createdAt entity,
          id = id entity,
          lookupStatus = lookupStatus entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          mobileNumber = mobileNumber_,
          numberOfStages = numberOfStages entity,
          personId = personId entity,
          routePairs = routePairs entity,
          umisStudentDetailsId = umisStudentDetailsId entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    mobileNumber_ <- fst <$> decryptItem (mobileNumber entity)
    pure
      ( StudentPassDetails
          { applicableRouteIds = applicableRouteIds entity,
            createdAt = createdAt entity,
            id = id entity,
            lookupStatus = lookupStatus entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            mobileNumber = mobileNumber_,
            numberOfStages = numberOfStages entity,
            personId = personId entity,
            routePairs = routePairs entity,
            umisStudentDetailsId = umisStudentDetailsId entity,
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
  = OTP_VERIFIED
  | UMIS_NOT_FOUND
  | LINKED
  | INELIGIBLE
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''StudentPassDetailsStatus)

$(Kernel.Utils.TH.mkHttpInstancesForEnum ''StudentPassDetailsStatus)
