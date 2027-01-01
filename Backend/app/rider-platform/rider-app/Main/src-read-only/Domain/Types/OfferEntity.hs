{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.OfferEntity where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Lib.Payment.Domain.Types.Offer
import qualified Tools.Beam.UtilsTH

data OfferEntity = OfferEntity
  { amountSaved :: Kernel.Types.Common.HighPrecMoney,
    appliedCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    autoApply :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    discountAmount :: Kernel.Types.Common.HighPrecMoney,
    entityId :: Kernel.Prelude.Text,
    entityType :: Domain.Types.OfferEntity.EntityType,
    fixedPriceIncludedCharges :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    frequencyType :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.Offer.OfferFrequency,
    id :: Kernel.Types.Id.Id Domain.Types.OfferEntity.OfferEntity,
    isHidden :: Kernel.Prelude.Bool,
    maxApplyCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    offerCode :: Kernel.Prelude.Text,
    offerDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    offerId :: Kernel.Prelude.Text,
    offerSponsoredBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    offerTitle :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    offerTnc :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutAmount :: Kernel.Types.Common.HighPrecMoney,
    postOfferAmount :: Kernel.Types.Common.HighPrecMoney,
    showMilestoneCard :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show)

data EntityType
  = BOOKING
  | RIDE
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''EntityType)

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum ''EntityType)
