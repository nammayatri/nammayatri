{-# LANGUAGE DeriveTraversable #-}

module BecknV2.OnDemand.FareBreakup.Core
  ( RideTaxRates (..),
    BreakupLine (..),
    TaxTags (..),
    taxTags,
    tagTitle,
    tagTitles,
    taxTitles,
    taxAmountTitles,
    isChargeTitle,
    isTaxTitle,
    componentLines,
    discountableAmount,
    offerChargeCode,
    fixedPriceChargeCodes,
    clampDiscount,
    clampOfferDiscount,
    collectPaymentPayable,
    includedChargesDiscountLines,
    chargesDiscountTotal,
    rateCardLineTitle,
    withoutHiddenLines,
    withoutBoothLines,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.List as List
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..))

data RideTaxRates a = RideTaxRates
  { rideFare :: a,
    toll :: a,
    parking :: a,
    airportEntryFee :: a,
    cancellationFee :: a,
    platformFee :: a,
    paymentCharge :: a
  }
  deriving stock (Show, Read, Eq, Generic, Functor, Foldable, Traversable)

instance ToJSON a => ToJSON (RideTaxRates a)

instance FromJSON a => FromJSON (RideTaxRates a)

instance (Typeable a, ToSchema a) => ToSchema (RideTaxRates a)

instance Applicative RideTaxRates where
  pure x = RideTaxRates x x x x x x x
  f <*> x =
    RideTaxRates
      { rideFare = f.rideFare x.rideFare,
        toll = f.toll x.toll,
        parking = f.parking x.parking,
        airportEntryFee = f.airportEntryFee x.airportEntryFee,
        cancellationFee = f.cancellationFee x.cancellationFee,
        platformFee = f.platformFee x.platformFee,
        paymentCharge = f.paymentCharge x.paymentCharge
      }

data BreakupLine = BreakupLine
  { title :: Text,
    amount :: HighPrecMoney
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

chargeTitles :: RideTaxRates [Text]
chargeTitles =
  RideTaxRates
    { rideFare = [],
      toll = [show Enums.TOLL_CHARGES],
      parking = [show Enums.PARKING_CHARGE, show Enums.PARKING_CHARGES],
      airportEntryFee = [show Enums.AIRPORT_PARKING_CHARGE, show Enums.AIRPORT_ENTRY_FEE],
      cancellationFee = [show Enums.CANCELLATION_CHARGES, show Enums.RIDE_CANCELLATION_CHARGES],
      platformFee = [show Enums.PLATFORM_FEE],
      paymentCharge = [show Enums.PAYMENT_CHARGE]
    }

data TaxTags = TaxTags
  { tax :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle]),
    cgst :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle]),
    sgst :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle]),
    igst :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle])
  }

taxTags :: RideTaxRates TaxTags
taxTags =
  RideTaxRates
    { rideFare = taxTags' (Enums.RIDE_FARE_TAX, [Enums.RIDE_FARE_VAT, Enums.RIDE_VAT, Enums.TAX, Enums.FIXED_GOVERNMENT_RATE]) Enums.RIDE_FARE_CGST Enums.RIDE_FARE_SGST Enums.RIDE_FARE_IGST,
      toll = taxTags' (Enums.TOLL_TAX, [Enums.TOLL_VAT, Enums.TOLL_FARE_TAX]) Enums.TOLL_CGST Enums.TOLL_SGST Enums.TOLL_IGST,
      parking = taxTags' (Enums.PARKING_TAX, [Enums.PARKING_VAT, Enums.PARKING_CHARGE_TAX]) Enums.PARKING_CGST Enums.PARKING_SGST Enums.PARKING_IGST,
      airportEntryFee = TaxTags {tax = (Enums.AIRPORT_PARKING_CHARGE_TAX, [Enums.AIRPORT_PARKING_CHARGE_VAT, Enums.AIRPORT_ENTRY_FEE_TAX, Enums.AIRPORT_ENTRY_FEE_VAT]), cgst = (Enums.AIRPORT_PARKING_CHARGE_CGST, [Enums.AIRPORT_ENTRY_FEE_CGST]), sgst = (Enums.AIRPORT_PARKING_CHARGE_SGST, [Enums.AIRPORT_ENTRY_FEE_SGST]), igst = (Enums.AIRPORT_PARKING_CHARGE_IGST, [Enums.AIRPORT_ENTRY_FEE_IGST])},
      cancellationFee = taxTags' (Enums.CANCELLATION_FEE_TAX, [Enums.CANCELLATION_FEE_VAT, Enums.RIDE_CANCELLATION_TAX, Enums.CANCELLATION_TAX]) Enums.CANCELLATION_FEE_CGST Enums.CANCELLATION_FEE_SGST Enums.CANCELLATION_FEE_IGST,
      platformFee = TaxTags {tax = (Enums.PLATFORM_FEE_VAT, []), cgst = (Enums.PLATFORM_FEE_CGST, [Enums.CGST]), sgst = (Enums.PLATFORM_FEE_SGST, [Enums.SGST]), igst = (Enums.PLATFORM_FEE_IGST, [])},
      paymentCharge = taxTags' (Enums.PAYMENT_CHARGE_TAX, [Enums.PAYMENT_CHARGE_VAT]) Enums.PAYMENT_CHARGE_CGST Enums.PAYMENT_CHARGE_SGST Enums.PAYMENT_CHARGE_IGST
    }
  where
    taxTags' taxTag cgstTag sgstTag igstTag = TaxTags {tax = taxTag, cgst = (cgstTag, []), sgst = (sgstTag, []), igst = (igstTag, [])}

tagTitle :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle]) -> Text
tagTitle = show . fst

tagTitles :: (Enums.QuoteBreakupTitle, [Enums.QuoteBreakupTitle]) -> [Text]
tagTitles (current, legacy) = map show (current : legacy)

taxAmountTitles :: RideTaxRates [Text]
taxAmountTitles = (tagTitles . (.tax) <$> taxTags) {platformFee = taxTitles.platformFee}

taxTitles :: RideTaxRates [Text]
taxTitles = (\tags -> concatMap tagTitles [tags.tax, tags.cgst, tags.sgst, tags.igst]) <$> taxTags

isChargeTitle :: RideTaxRates (Text -> Bool)
isChargeTitle =
  RideTaxRates
    { rideFare = const False,
      toll = (`elem` chargeTitles.toll),
      parking = (`elem` chargeTitles.parking),
      airportEntryFee = (`elem` chargeTitles.airportEntryFee),
      cancellationFee = (`elem` chargeTitles.cancellationFee),
      platformFee = (`elem` chargeTitles.platformFee),
      paymentCharge = (`elem` chargeTitles.paymentCharge)
    }

isTaxTitle :: Text -> Bool
isTaxTitle t = any (t `elem`) taxTitles

nonDiscountableTitles :: [Text]
nonDiscountableTitles =
  map
    show
    [ Enums.PET_CHARGES,
      Enums.STATE_ENTRY_PERMIT_CHARGES,
      Enums.DRIVER_SELECTED_FARE,
      Enums.CUSTOMER_SELECTED_FARE,
      Enums.INSURANCE_CHARGES,
      Enums.CARD_CHARGES_ON_FARE,
      Enums.CARD_CHARGES_FIXED,
      Enums.SAFETY_PLUS_CHARGES,
      Enums.NO_CHARGES,
      Enums.LUGGAGE_CHARGE,
      Enums.DRIVER_ALLOWANCE,
      Enums.AIRPORT_CONVENIENCE_FEE,
      Enums.RETURN_FEE,
      Enums.BOOTH_CHARGE,
      Enums.SCHEDULING_CHARGE,
      Enums.RIDE_EDIT_CHARGE,
      Enums.AC_UPGRADE_CHARGE,
      Enums.NEGOTIATED_FARE_DELTA,
      Enums.ADD_ON_CHARGES,
      Enums.NYREGULAR_SUBSCRIPTION_CHARGE,
      Enums.BUYER_ADDITIONAL_AMOUNT,
      Enums.DRIVER_BATA
    ]

linesAmount :: (Text -> Bool) -> [BreakupLine] -> HighPrecMoney
linesAmount matches ls = sum [l.amount | l <- ls, matches l.title]

componentLines :: [BreakupLine] -> RideTaxRates (HighPrecMoney, HighPrecMoney)
componentLines ls = perComponent {rideFare = (linesAmount isRideFareCharge ls, snd perComponent.rideFare)}
  where
    perComponent = (\isCharge titles -> (linesAmount isCharge ls, linesAmount (`elem` titles) ls)) <$> isChargeTitle <*> taxAmountTitles
    isRideFareCharge t = not (isTaxTitle t || or (($ t) <$> isChargeTitle))

rateCardLineTitle :: Text -> Maybe Text
rateCardLineTitle = T.stripSuffix "_FARE_PARAM"

legacySummaryTitles :: [Text]
legacySummaryTitles =
  [ "RIDE_FARE_DISCOUNT_APPLICABLE_TAX_EXCLUSIVE",
    "RIDE_FARE_DISCOUNT_APPLICABLE_TAX",
    "RIDE_FARE_NON_DISCOUNT_APPLICABLE_TAX_EXCLUSIVE",
    "RIDE_FARE_NON_DISCOUNT_APPLICABLE_TAX",
    "TOLL_FARE_TAX_EXCLUSIVE",
    "CANCELLATION_FEE_TAX_EXCLUSIVE",
    "PARKING_CHARGE_TAX_EXCLUSIVE",
    "PAYMENT_CHARGE_TAX_EXCLUSIVE",
    "PAYMENT_CHARGE_RATE",
    "PAYMENT_CHARGE_VAT_PCT"
  ]

legacySummaryTaxTitles :: [Text]
legacySummaryTaxTitles = map show [Enums.TOLL_FARE_TAX, Enums.CANCELLATION_TAX, Enums.PARKING_CHARGE_TAX, Enums.PAYMENT_CHARGE_TAX]

withoutHiddenLines :: (a -> Text) -> [a] -> [a]
withoutHiddenLines titleOf items = filter (not . isHidden . titleOf) items
  where
    hasLegacySummary = any ((`elem` legacySummaryTitles) . titleOf) items
    isHidden t = t `elem` legacySummaryTitles || (hasLegacySummary && t `elem` legacySummaryTaxTitles)

withoutBoothLines :: Bool -> (a -> Text) -> [a] -> [a]
withoutBoothLines edcCollectsParking titleOf = filter (not . (edcCollectsParking &&) . isBoothLine . titleOf)
  where
    isBoothLine t = any (\(isCharge, titles) -> isCharge t || t `elem` titles) [(isChargeTitle.parking, taxTitles.parking), (isChargeTitle.airportEntryFee, taxTitles.airportEntryFee)]

clampDiscount :: HighPrecMoney -> [BreakupLine] -> HighPrecMoney -> HighPrecMoney
clampDiscount fare ls discount = max 0 (min discount (discountableAmount fare ls))

-- | A fixed-price offer may discount the discountable amount and the charges it includes, named by their
--   charge codes; any other offer only the discountable amount.
clampOfferDiscount :: Maybe [Text] -> HighPrecMoney -> [BreakupLine] -> HighPrecMoney -> HighPrecMoney
clampOfferDiscount Nothing fare ls discount = clampDiscount fare ls discount
clampOfferDiscount (Just includedCharges) fare ls discount =
  max 0 (min discount (discountableAmount fare ls + linesAmount (maybe False (`elem` includedCharges) . offerChargeCode) ls))

-- | Collect payment: what the rider pays for a mid-ride fare snapshot, the fare minus the offer discount (never
--   below 0) plus the tip. The driver side (amount to collect) and the rider side (payable, push) both use this,
--   so the two apps always show the same number.
collectPaymentPayable ::
  -- | The fare, before the offer discount.
  HighPrecMoney ->
  -- | Offer discount.
  Maybe HighPrecMoney ->
  -- | Tip.
  Maybe HighPrecMoney ->
  HighPrecMoney
collectPaymentPayable fare mbDiscount mbTip = max 0 (fare - fromMaybe 0 mbDiscount) + fromMaybe 0 mbTip

-- | The part of a fixed-price discount above the discountable amount, taken off the lines of the charges the
--   offer includes: toll, parking, airport entry fee, cancellation fee, platform fee, then the rest, each charge
--   before its tax. The order does not depend on how the breakup is listed, so the rider and driver sides agree.
--   Each line keeps its title and carries the amount taken off it.
includedChargesDiscountLines :: [Text] -> HighPrecMoney -> [BreakupLine] -> HighPrecMoney -> [BreakupLine]
includedChargesDiscountLines includedCharges fare ls discount =
  snd $ List.mapAccumL takeFromLine (max 0 (discount - discountableAmount fare ls)) (List.sortOn allocationOrder (filter (maybe False (`elem` includedCharges) . offerChargeCode . (.title)) ls))
  where
    allocationOrder line = (chargeRank line.title, isTaxTitle line.title, line.title)
    chargeRank title = fromMaybe (length rankedCharges) (List.findIndex (\(isCharge, titles) -> isCharge title || title `elem` titles) rankedCharges)
    rankedCharges = [(isChargeTitle.toll, taxTitles.toll), (isChargeTitle.parking, taxTitles.parking), (isChargeTitle.airportEntryFee, taxTitles.airportEntryFee), (isChargeTitle.cancellationFee, taxTitles.cancellationFee), (isChargeTitle.platformFee, taxTitles.platformFee)]
    takeFromLine discountLeft line =
      let taken = max 0 (min discountLeft line.amount)
       in (discountLeft - taken, BreakupLine line.title taken)

-- | The part of a discount taken off the toll, parking, airport entry fee and cancellation fee, with their taxes.
chargesDiscountTotal :: RideTaxRates (HighPrecMoney, HighPrecMoney) -> HighPrecMoney
chargesDiscountTotal chargesDiscount = sum [amount + tax | (amount, tax) <- [chargesDiscount.toll, chargesDiscount.parking, chargesDiscount.airportEntryFee, chargesDiscount.cancellationFee]]

discountableAmount :: HighPrecMoney -> [BreakupLine] -> HighPrecMoney
discountableAmount fare ls =
  max 0 (fare - nonRideCharges - linesAmount (\t -> t `elem` nonDiscountableTitles || isJust (Enums.gateFeeBreakupItemName t)) ls)
  where
    lineSums = componentLines ls
    nonRideCharges = sum (uncurry (+) <$> lineSums) - uncurry (+) lineSums.rideFare

-- | The charge a line outside the discountable amount belongs to, named by that charge's title.
--   A tax line maps to the charge it is levied on, and every gate's fee maps to GATE_FEES.
offerChargeCode :: Text -> Maybe Text
offerChargeCode title
  | isJust (Enums.gateFeeBreakupItemName title) = Just "GATE_FEES"
  | title `elem` nonDiscountableTitles = Just title
  | otherwise = listToMaybe [chargeTitle | (chargeTitle : _, componentTitles) <- toList ((,) <$> chargeTitles <*> ((<>) <$> chargeTitles <*> taxAmountTitles)), title `elem` componentTitles]

-- | Charge codes a fixed-price offer can include. The payment charge is left out because it is priced on what
--   the rider pays, and fare changes the rider or driver chose because the company would pay for them.
fixedPriceChargeCodes :: [Text]
fixedPriceChargeCodes =
  "GATE_FEES" :
  [chargeTitle | chargeTitle : _ <- toList chargeTitles {paymentCharge = []}]
    <> filter (`notElem` notIncludable) nonDiscountableTitles
  where
    notIncludable = map show [Enums.NO_CHARGES, Enums.NYREGULAR_SUBSCRIPTION_CHARGE, Enums.CUSTOMER_SELECTED_FARE, Enums.DRIVER_SELECTED_FARE, Enums.NEGOTIATED_FARE_DELTA, Enums.RIDE_EDIT_CHARGE, Enums.AC_UPGRADE_CHARGE]
