{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FareAlertSubscription where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.External.Encryption
import qualified Kernel.External.Encryption.WithFallback
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data FareAlertSubscriptionE e = FareAlertSubscription
  { alertType :: Domain.Types.FareAlertSubscription.FareAlertType,
    email :: Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FareAlertSubscription.FareAlertSubscription,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    subscribedBy :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

type FareAlertSubscription = FareAlertSubscriptionE 'AsEncrypted

type DecryptedFareAlertSubscription = FareAlertSubscriptionE 'AsUnencrypted

instance EncryptedItem FareAlertSubscription where
  type Unencrypted FareAlertSubscription = (DecryptedFareAlertSubscription, HashSalt)
  encryptItem (entity, salt) = do
    email_ <- encryptItem (email entity, salt)
    pure
      FareAlertSubscription
        { alertType = alertType entity,
          email = email_,
          id = id entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          subscribedBy = subscribedBy entity,
          createdAt = createdAt entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    email_ <- fst <$> decryptItem (email entity)
    pure
      ( FareAlertSubscription
          { alertType = alertType entity,
            email = email_,
            id = id entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            subscribedBy = subscribedBy entity,
            createdAt = createdAt entity,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' FareAlertSubscription where
  type UnencryptedItem FareAlertSubscription = DecryptedFareAlertSubscription
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

data FareAlertType
  = AREA_VEHICLES
  | ADJUSTMENTS
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''FareAlertType)
