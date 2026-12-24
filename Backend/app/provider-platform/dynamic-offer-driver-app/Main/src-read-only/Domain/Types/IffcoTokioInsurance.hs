{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.IffcoTokioInsurance where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Encryption.WithFallback
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data IffcoTokioInsuranceE e = IffcoTokioInsurance
  { certificateNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Kernel.Prelude.Text),
    createdAt :: Kernel.Prelude.UTCTime,
    declarationId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    id :: Kernel.Types.Id.Id Domain.Types.IffcoTokioInsurance.IffcoTokioInsurance,
    iffcoStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    insuranceStatus :: Domain.Types.IffcoTokioInsurance.IffcoTokioInsuranceStatus,
    invoiceRequestNumber :: Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

type IffcoTokioInsurance = IffcoTokioInsuranceE 'AsEncrypted

type DecryptedIffcoTokioInsurance = IffcoTokioInsuranceE 'AsUnencrypted

instance EncryptedItem IffcoTokioInsurance where
  type Unencrypted IffcoTokioInsurance = (DecryptedIffcoTokioInsurance, HashSalt)
  encryptItem (entity, salt) = do
    certificateNumber_ <- encryptItem $ (,salt) <$> certificateNumber entity
    pure
      IffcoTokioInsurance
        { certificateNumber = certificateNumber_,
          createdAt = createdAt entity,
          declarationId = declarationId entity,
          driverId = driverId entity,
          id = id entity,
          iffcoStatus = iffcoStatus entity,
          insuranceStatus = insuranceStatus entity,
          invoiceRequestNumber = invoiceRequestNumber entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    certificateNumber_ <- fmap fst <$> decryptItem (certificateNumber entity)
    pure
      ( IffcoTokioInsurance
          { certificateNumber = certificateNumber_,
            createdAt = createdAt entity,
            declarationId = declarationId entity,
            driverId = driverId entity,
            id = id entity,
            iffcoStatus = iffcoStatus entity,
            insuranceStatus = insuranceStatus entity,
            invoiceRequestNumber = invoiceRequestNumber entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' IffcoTokioInsurance where
  type UnencryptedItem IffcoTokioInsurance = DecryptedIffcoTokioInsurance
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

data IffcoTokioInsuranceStatus
  = PENDING
  | INSURED
  | FAILED
  deriving (Read, Show, Eq, Generic, FromJSON, ToJSON, ToSchema, ToParamSchema, Ord)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''IffcoTokioInsuranceStatus)
