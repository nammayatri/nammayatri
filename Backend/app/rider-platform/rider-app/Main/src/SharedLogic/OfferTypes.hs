module SharedLogic.OfferTypes where

import qualified Data.Aeson
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Lib.Payment.Domain.Types.Offer as DOffer

data CumulativeOfferResp = CumulativeOfferResp
  { offerTitle :: Text,
    offerDescription :: Text,
    offerSponsoredBy :: [Text],
    offerIds :: [Text],
    offerListResp :: [OfferRespAPIEntity],
    -- Opaque client-owned payload (e.g. offerStyle theming): the backend
    -- passes it through from CUMULATIVE_OFFER_POLICY untouched so new client
    -- fields never need a backend change.
    metadata :: Maybe Data.Aeson.Value,
    promoCard :: Maybe PromoCard,
    greetingLottieUrl :: Maybe Text,
    selectedOffer :: Maybe SelectedOfferAPIEntity
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- | The same offer card with another quote's struck-through fare.
withSelectedOffer :: Maybe SelectedOfferAPIEntity -> CumulativeOfferResp -> CumulativeOfferResp
withSelectedOffer mbSelected CumulativeOfferResp {..} = CumulativeOfferResp {selectedOffer = mbSelected, ..}

-- | The offer picked for display, priced for the order the screen was built
--   with (orderAmount -> offeredAmount), plus its rule so the client can price
--   the order again when the rider changes the tickets. For a total T:
--     T outside [minOrderAmount, maxOrderAmount] -> normal fare;
--     discount = PERCENTAGE: T * offerValue / 100
--                ABSOLUTE: offerValue
--                FIXED_EFFECTIVE_AMOUNT: T - offerValue;
--     discount capped at maxBenefitAmount, rounded with roundOffFunction to
--     roundOffDecimalPlaces (default: half up, 2 places), then kept within 0..T;
--     offered price = T - discount (no discount -> normal fare).
data SelectedOfferAPIEntity = SelectedOfferAPIEntity
  { offerId :: Text,
    offerCode :: Text,
    -- | Price of the order on the screen before and after the offer.
    orderAmount :: HighPrecMoney,
    offeredAmount :: HighPrecMoney,
    -- | "PERCENTAGE", "ABSOLUTE" or "FIXED_EFFECTIVE_AMOUNT"
    calculationRule :: Maybe Text,
    offerValue :: Maybe HighPrecMoney,
    -- | Cap on the discount per order; absent = no cap.
    maxBenefitAmount :: Maybe HighPrecMoney,
    -- | Order amount range the offer applies to; absent = no limit.
    minOrderAmount :: Maybe HighPrecMoney,
    maxOrderAmount :: Maybe HighPrecMoney,
    -- | "ROUND_DOWN", "ROUND_UP" or absent (half up)
    roundOffFunction :: Maybe Text,
    -- | "ZERO", "ONE" or absent (two)
    roundOffDecimalPlaces :: Maybe Text
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UsedOfferAPIEntity = UsedOfferAPIEntity
  { offerId :: Text,
    offerCode :: Text,
    offerTitle :: Maybe Text,
    offerDescription :: Maybe Text,
    offerType :: Maybe DOffer.OfferType,
    appliedCount :: Int,
    totalAppliedCount :: Int,
    maxApplyCount :: Maybe Int,
    frequencyType :: Maybe DOffer.OfferFrequency,
    isUsedUp :: Bool,
    totalDiscountAmount :: Maybe HighPrecMoney,
    totalCashbackAmount :: Maybe HighPrecMoney,
    lastAppliedAt :: UTCTime
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PromoCard = PromoCard
  { header :: Maybe Text,
    title :: Maybe Text,
    subtitle :: Maybe Text,
    subtitleInfo :: Maybe Text,
    imageUrl :: Maybe Text,
    lottieUrl :: Maybe Text,
    textColor :: Maybe Text,
    bgGradientColors :: Maybe [Text]
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferRespAPIEntity = OfferRespAPIEntity
  { offerId :: Text,
    offerTitle :: Maybe Text,
    offerDescription :: Maybe Text,
    offerTnc :: Maybe Text,
    offerSponsoredBy :: Maybe Text,
    offerCode :: Text,
    autoApply :: Bool,
    isHidden :: Bool,
    amountSaved :: HighPrecMoney,
    postOfferAmount :: HighPrecMoney,
    estimatedAmountSaved :: HighPrecMoney,
    estimatedPostOfferAmount :: HighPrecMoney,
    offerType :: Maybe DOffer.OfferType,
    minimumAmount :: Maybe HighPrecMoney,
    frequencyType :: Maybe DOffer.OfferFrequency,
    appliedCount :: Maybe Int,
    maxApplyCount :: Maybe Int,
    showMilestoneCard :: Maybe Bool
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
