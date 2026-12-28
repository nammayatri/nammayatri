{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DriverGovtScheme where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data DriverGovtSchemeE e = DriverGovtScheme
  { consentStatus :: Kernel.Prelude.Maybe Domain.Types.DriverGovtScheme.SchemeConsentStatus,
    createdAt :: Kernel.Prelude.UTCTime,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    id :: Kernel.Types.Id.Id Domain.Types.DriverGovtScheme.DriverGovtScheme,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    panNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    pranNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    scheme :: Domain.Types.DriverGovtScheme.GovtScheme,
    uanNumber :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

type DriverGovtScheme = DriverGovtSchemeE 'AsEncrypted

type DecryptedDriverGovtScheme = DriverGovtSchemeE 'AsUnencrypted

instance EncryptedItem DriverGovtScheme where
  type Unencrypted DriverGovtScheme = (DecryptedDriverGovtScheme, HashSalt)
  encryptItem (entity, salt) = do
    panNumber_ <- encryptItem $ (,salt) <$> panNumber entity
    pranNumber_ <- encryptItem $ (,salt) <$> pranNumber entity
    uanNumber_ <- encryptItem $ (,salt) <$> uanNumber entity
    pure
      DriverGovtScheme
        { consentStatus = consentStatus entity,
          createdAt = createdAt entity,
          driverId = driverId entity,
          id = id entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          panNumber = panNumber_,
          pranNumber = pranNumber_,
          scheme = scheme entity,
          uanNumber = uanNumber_,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    panNumber_ <- fmap fst <$> decryptItem (panNumber entity)
    pranNumber_ <- fmap fst <$> decryptItem (pranNumber entity)
    uanNumber_ <- fmap fst <$> decryptItem (uanNumber entity)
    pure
      ( DriverGovtScheme
          { consentStatus = consentStatus entity,
            createdAt = createdAt entity,
            driverId = driverId entity,
            id = id entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            panNumber = panNumber_,
            pranNumber = pranNumber_,
            scheme = scheme entity,
            uanNumber = uanNumber_,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' DriverGovtScheme where
  type UnencryptedItem DriverGovtScheme = DecryptedDriverGovtScheme
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

data GovtScheme
  = NPS
  | ESHRAM
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SchemeConsentStatus
  = GIVEN
  | DECLINED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''GovtScheme)

$(mkHttpInstancesForEnum ''GovtScheme)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SchemeConsentStatus)
