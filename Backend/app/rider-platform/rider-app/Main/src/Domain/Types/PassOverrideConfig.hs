module Domain.Types.PassOverrideConfig where

import qualified BecknV2.FRFS.Enums as Spec
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Kernel.Prelude
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Utils.JSON (constructorsWithSnakeCase)

newtype OverrideBenefitConfig = OverrideBenefitConfig
  { overrideBenefits :: [OverrideBenefitEntry]
  }
  deriving (Generic, Show, Eq, ToSchema)

data OverrideBenefitEntry
  = TicketBenefit OverrideBenefit
  | PassTicketBenefit PassTicketBenefitConfig
  | -- | One Pass: a stored-value purse rather than a saving on a fare. It covers a ticket outright
    -- as long as the purse can afford it, so it carries no saving of its own and no trip count.
    PointsBenefit PointsBenefitConfig
  deriving (Generic, Show, Eq, ToSchema)

-- | One Pass. The grant defaults to the term's own @amount@, so granted-equals-paid holds unless a
-- row deliberately overrides it with @granted_points@ (a launch price below face value, or a cheap
-- sandbox purse). An override makes Revenue and RideCredit stop netting to zero for that term.
--
-- Carries no service tiers. Unlike a route pass, One Pass is not priced against a tier — a bus
-- ticket's tier comes from the vehicle the rider boards, and metro and subway have one tier each.
data PointsBenefitConfig = PointsBenefitConfig
  { -- | Modes this purse may buy tickets for. A pass for every mode lists them all; empty is
    -- rejected by 'validateEntry' rather than silently meaning "none".
    applicableVehicleTypes :: [Spec.VehicleCategory],
    -- | Points credited on grant, when the face value differs from the price paid. 'Nothing' grants
    -- exactly what the term was bought for.
    grantedPoints :: Maybe HighPrecMoney,
    -- | Ceiling on any one ticket, so a whole purse cannot drain into a single long-distance fare.
    maxFarePerTicket :: Maybe HighPrecMoney,
    maxTicketsPerBooking :: Maybe Int,
    -- | Whether the purse may fund more than one leg of a journey.
    allowMultimodal :: Maybe Bool,
    -- | Rechargeable amounts to offer the rider. 'Nothing'/empty means the client lets the rider
    -- type an amount instead.
    topUpRecommendations :: Maybe [PointsTopUpTier],
    -- | Percentage of each fare the purse covers. 'Nothing' defaults to 100 -- the purse pays the
    -- ticket outright, which is what makes it a purse rather than a discount.
    percentageCovered :: Maybe HighPrecMoney,
    -- | Whether the purse has no trip-count limit of its own, its balance being the only meter.
    -- 'Nothing' defaults to 'True'.
    unlimitedTripCount :: Maybe Bool
  }
  deriving (Generic, Show, Eq, ToSchema)

-- | One rechargeable amount a purse purchase can be made at. 'amount' is what the rider pays,
-- 'points' is what the purse is credited -- equal unless this tier is a promotion.
data PointsTopUpTier = PointsTopUpTier
  { amount :: HighPrecMoney,
    points :: HighPrecMoney
  }
  deriving (Generic, Show, Eq, ToSchema)

data PassTicketBenefitConfig = PassTicketBenefitConfig
  { pricing :: PassPricingConfig,
    benefit :: OverrideBenefit
  }
  deriving (Generic, Show, Eq, ToSchema)

data PassPricingConfig = PassPricingConfig
  { percentageSaving :: Maybe PercentageSaving,
    fixedSaving :: Maybe FixedSaving,
    primaryServiceTier :: Spec.ServiceTierType,
    maximumPurchaseableTripCount :: Int,
    variableTripCount :: Maybe Bool,
    tripCountRecommendations :: Maybe [Int],
    unlimitedPricedTripCount :: Maybe Int,
    allowRoundTripPurchase :: Maybe Bool,
    roundTripRecommendations :: Maybe [Int]
  }
  deriving (Generic, Show, Eq, ToSchema)

data OverrideBenefit = OverrideBenefit
  { percentageSaving :: Maybe PercentageSaving,
    fixedSaving :: Maybe FixedSaving,
    unlimitedTripCount :: Maybe Bool,
    maximumTripCount :: Maybe Int,
    breakoffTripCount :: Maybe Int,
    maxTicketQuantityPerOverride :: Maybe Int,
    enforceStopPair :: Maybe Bool,
    allowRoundTrip :: Maybe Bool,
    allowCheaperStopPairs :: Maybe Bool
  }
  deriving (Generic, Show, Eq, ToSchema)

data PercentageSaving = PercentageSaving
  { applicableValue :: HighPrecMoney,
    enabled :: Maybe Bool
  }
  deriving (Generic, Show, Eq, ToSchema)

data FixedSaving = FixedSaving
  { applicableValue :: HighPrecMoney,
    currencyType :: Maybe Currency,
    enabled :: Maybe Bool
  }
  deriving (Generic, Show, Eq, ToSchema)

instance FromJSON OverrideBenefitConfig where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON OverrideBenefitConfig where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON OverrideBenefitEntry where
  parseJSON value@(Object obj)
    | KM.member "tag" obj = genericParseJSON constructorsWithSnakeCase value
  parseJSON value = TicketBenefit <$> parseJSON value

instance ToJSON OverrideBenefitEntry where
  toJSON (TicketBenefit benefit) = toJSON benefit
  toJSON entry = genericToJSON constructorsWithSnakeCase entry

instance FromJSON PointsBenefitConfig where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON PointsBenefitConfig where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON PointsTopUpTier where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON PointsTopUpTier where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON PassTicketBenefitConfig where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON PassTicketBenefitConfig where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON PassPricingConfig where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON PassPricingConfig where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON OverrideBenefit where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON OverrideBenefit where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON PercentageSaving where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON PercentageSaving where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON FixedSaving where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON FixedSaving where
  toJSON = genericToJSON constructorsWithSnakeCase

entryBenefit :: OverrideBenefitEntry -> OverrideBenefit
entryBenefit (TicketBenefit benefit) = benefit
entryBenefit (PassTicketBenefit config) = config.benefit
entryBenefit (PointsBenefit config) = pointsCoverageBenefit config

entryPricing :: OverrideBenefitEntry -> Maybe PassPricingConfig
entryPricing (TicketBenefit _) = Nothing
entryPricing (PassTicketBenefit config) = Just config.pricing
entryPricing (PointsBenefit _) = Nothing

entryPoints :: OverrideBenefitEntry -> Maybe PointsBenefitConfig
entryPoints (PointsBenefit config) = Just config
entryPoints _ = Nothing

-- | One Pass expressed in the vocabulary every existing pass path already speaks, so none of them
-- need a points branch: a (normally 100%) saving makes 'applyOverrideBenefit' price every ticket at
-- zero, and an unlimited trip count keeps the trip meter out of it (the purse balance is the meter).
-- Both are config-driven, defaulting to that behaviour, rather than literals here.
--
-- Stop pairs are left unset, so 'coversStopPair' admits any pair — One Pass is not tied to a route.
pointsCoverageBenefit :: PointsBenefitConfig -> OverrideBenefit
pointsCoverageBenefit config =
  OverrideBenefit
    { percentageSaving = Just PercentageSaving {applicableValue = fromMaybe 100 config.percentageCovered, enabled = Just True},
      fixedSaving = Nothing,
      unlimitedTripCount = Just (fromMaybe True config.unlimitedTripCount),
      maximumTripCount = Nothing,
      breakoffTripCount = Nothing,
      maxTicketQuantityPerOverride = config.maxTicketsPerBooking,
      enforceStopPair = Nothing,
      allowRoundTrip = Nothing,
      allowCheaperStopPairs = Nothing
    }

-- | Modes a pass may be used for. A points purse carries its own list; every other kind of pass is
-- the single mode on the catalog row, which is exactly today's behaviour.
entryVehicleTypes :: Spec.VehicleCategory -> OverrideBenefitEntry -> [Spec.VehicleCategory]
entryVehicleTypes passVehicleType = \case
  PointsBenefit config -> config.applicableVehicleTypes
  _ -> [passVehicleType]

firstEntry :: OverrideBenefitConfig -> Maybe OverrideBenefitEntry
firstEntry config = listToMaybe config.overrideBenefits
