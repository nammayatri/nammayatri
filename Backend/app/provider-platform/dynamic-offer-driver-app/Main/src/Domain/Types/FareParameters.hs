{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE DerivingVia #-}

module Domain.Types.FareParameters where

import qualified Domain.Types.ConditionalCharges as DAC
import qualified Domain.Types.FarePolicy as FP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.GenericPretty (PrettyShow (..))
import qualified Lib.Types.SpecialLocation as SL
import Tools.Beam.UtilsTH (mkBeamInstancesForEnum)

data FareParameters = FareParameters
  { id :: Id FareParameters,
    driverSelectedFare :: Maybe HighPrecMoney,
    customerExtraFee :: Maybe HighPrecMoney,
    negativeFareAdjustment :: Maybe HighPrecMoney,
    serviceCharge :: Maybe HighPrecMoney,
    parkingCharge :: Maybe HighPrecMoney,
    stopCharges :: Maybe HighPrecMoney,
    govtCharges :: Maybe HighPrecMoney,
    baseFare :: HighPrecMoney,
    waitingCharge :: Maybe HighPrecMoney,
    rideExtraTimeFare :: Maybe HighPrecMoney,
    nightShiftCharge :: Maybe HighPrecMoney,
    nightShiftRateIfApplies :: Maybe Double,
    fareParametersDetails :: FareParametersDetails,
    tollCharges :: Maybe HighPrecMoney,
    congestionCharge :: Maybe HighPrecMoney,
    petCharges :: Maybe HighPrecMoney,
    driverAllowance :: Maybe HighPrecMoney,
    airportConvenienceFee :: Maybe HighPrecMoney,
    businessDiscount :: Maybe HighPrecMoney,
    personalDiscount :: Maybe HighPrecMoney,
    priorityCharges :: Maybe HighPrecMoney,
    congestionChargeViaDp :: Maybe HighPrecMoney,
    insuranceCharge :: Maybe HighPrecMoney,
    cardCharge :: Maybe CardCharge,
    luggageCharge :: Maybe HighPrecMoney,
    returnFeeCharge :: Maybe HighPrecMoney,
    boothCharge :: Maybe HighPrecMoney,
    schedulingCharge :: Maybe HighPrecMoney,
    platformFee :: Maybe HighPrecMoney,
    sgst :: Maybe HighPrecMoney,
    cgst :: Maybe HighPrecMoney,
    tdsAmount :: Maybe HighPrecMoney,
    tdsRate :: Maybe Double,
    tdsProcessedAt :: Maybe UTCTime,
    platformFeeChargesBy :: FP.PlatformFeeMethods,
    currency :: Currency,
    updatedAt :: UTCTime,
    merchantId :: Maybe (Id DM.Merchant),
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    conditionalCharges :: [DAC.ConditionalCharges],
    customerGateFeeItems :: Maybe [CustomerGateFeeItem],
    shouldApplyBusinessDiscount :: Bool,
    shouldApplyPersonalDiscount :: Bool,
    driverCancellationNotAllowed :: Maybe Bool,
    -- | Payment processing fee (blended or method-specific)
    -- TODO: Will be enhanced when payment context is available
    paymentProcessingFee :: Maybe HighPrecMoney,
    -- | VAT on the payment charge. 'Nothing' on rows priced before the split,
    --   where 'paymentProcessingFee' still holds the VAT-inclusive blend.
    paymentProcessingFeeTax :: Maybe HighPrecMoney,
    isVatTaxType :: Maybe Bool,
    -- | Canonical fare-breakup partition, populated by
    --   'SharedLogic.FareCalculator.calculateFareParameters'. Sum of
    --   the 10, plus the payment charge and its VAT above, equals the fare sum. Ride is split by whether the
    --   customer offer discount applies; toll and cancellation are
    --   separate buckets. Each slot is 'Maybe' so pure GST mode
    --   (no V2 classification) can leave them 'Nothing'.
    discountApplicableRideFareTaxExclusive :: Maybe HighPrecMoney,
    discountApplicableRideFareTax :: Maybe HighPrecMoney,
    nonDiscountApplicableRideFareTaxExclusive :: Maybe HighPrecMoney,
    nonDiscountApplicableRideFareTax :: Maybe HighPrecMoney,
    tollFareTaxExclusive :: Maybe HighPrecMoney,
    tollFareTax :: Maybe HighPrecMoney,
    cancellationFeeTaxExclusive :: Maybe HighPrecMoney,
    cancellationTax :: Maybe HighPrecMoney,
    parkingChargeTaxExclusive :: Maybe HighPrecMoney,
    parkingChargeTax :: Maybe HighPrecMoney,
    fareSettlementType :: Maybe SL.FareSettlementType,
    -- | The BAP-negotiated fare's delta from the estimated fare at
    -- /select (ONDC v2.1.0 Pre-Order Bid, ONDC scheduled-ride pilot only) -- kept as its
    -- own field rather than folded into baseFare, so how much was
    -- negotiated for this transaction stays visible on its own.
    negotiatedFareDelta :: Maybe HighPrecMoney,
    -- | This estimate raised to its per-component fare-recompute ceiling,
    -- computed once in 'calculateFareParameters' when the fare policy has a
    -- cap config. Used to size holds and balance checks at offer/accept time.
    bufferedFare :: Maybe HighPrecMoney,
    -- | Total charge for the rider add-ons selected at /select
    -- (pricePerQuantity x selectedQuantity, priced from add_on_config at
    -- selection time and frozen here, so a later catalogue price edit never
    -- changes an existing quote's or booking's fare).
    --
    -- It is part of the fare sum, and exposed to 'buildComponentMap' as
    -- 'AddOnChargeComponent', so whether VAT/GST or commission applies to it is
    -- decided per fare policy by listing that component in the charge config's
    -- appliesOn (absent => neither applies). Shown to the rider as its own
    -- ADD_ON_CHARGES breakup line.
    addOnCharges :: Maybe HighPrecMoney,
    -- | Added when a rider's edit during the ride changes the route distance, from ride_edit_charge_config:
    -- a slab on the distance changed (vs the accepted distance) gives a percentage of the accepted ride fare.
    -- Part of the fare sum and its own RIDE_EDIT_CHARGE breakup line; no ride tax, commission or discount on it.
    -- Otherwise it counts as the driver's ride earnings: card payment fee, TDS and the prepaid ride debit apply.
    rideEditCharge :: Maybe HighPrecMoney,
    fareRoundOff :: Maybe HighPrecMoney,
    minimumFareAddition :: Maybe HighPrecMoney,
    -- | Added when the rider upgrades a ride on a non-AC tier to AC and the driver accepts, from the AC rule of
    -- ride_edit_charge_config: a flat amount, or a slab on the distance left. Fixed on accept; worked out again only
    -- when a destination or stop edit changes the distance left. Same treatment as 'rideEditCharge': part of the fare
    -- sum and its own AC_UPGRADE_CHARGE breakup line, no ride tax, commission or discount on it.
    acUpgradeCharge :: Maybe HighPrecMoney,
    rideTaxCgst :: Maybe HighPrecMoney,
    rideTaxSgst :: Maybe HighPrecMoney,
    rideTaxIgst :: Maybe HighPrecMoney,
    parkingTaxCgst :: Maybe HighPrecMoney,
    parkingTaxSgst :: Maybe HighPrecMoney,
    parkingTaxIgst :: Maybe HighPrecMoney,
    tollTaxCgst :: Maybe HighPrecMoney,
    tollTaxSgst :: Maybe HighPrecMoney,
    tollTaxIgst :: Maybe HighPrecMoney,
    airportEntryFee :: Maybe HighPrecMoney,
    airportEntryFeeTax :: Maybe HighPrecMoney,
    airportEntryFeeTaxCgst :: Maybe HighPrecMoney,
    airportEntryFeeTaxSgst :: Maybe HighPrecMoney,
    airportEntryFeeTaxIgst :: Maybe HighPrecMoney,
    paymentChargeTaxCgst :: Maybe HighPrecMoney,
    paymentChargeTaxSgst :: Maybe HighPrecMoney,
    paymentChargeTaxIgst :: Maybe HighPrecMoney,
    customerCancellationDues :: Maybe HighPrecMoney, -- Stores Tax Inclusive cancellation dues
    cancellationDuesTax :: Maybe HighPrecMoney,
    cancellationDuesTaxCgst :: Maybe HighPrecMoney,
    cancellationDuesTaxSgst :: Maybe HighPrecMoney,
    cancellationDuesTaxIgst :: Maybe HighPrecMoney
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data CardCharge = CardCharge
  { onFare :: Maybe HighPrecMoney,
    fixed :: Maybe HighPrecMoney
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data CustomerGateFeeItem = CustomerGateFeeItem
  { itemName :: Text,
    amount :: HighPrecMoney
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FareParametersDetails = ProgressiveDetails FParamsProgressiveDetails | SlabDetails FParamsSlabDetails | RentalDetails FParamsRentalDetails | InterCityDetails FParamsInterCityDetails | AmbulanceDetails FParamsAmbulanceDetails | SharedRouteDetails FParamsSharedRouteDetails
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FParamsProgressiveDetails = FParamsProgressiveDetails
  { deadKmFare :: HighPrecMoney,
    extraKmFare :: Maybe HighPrecMoney,
    rideDurationFare :: Maybe HighPrecMoney,
    currency :: Currency
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FParamsSlabDetails = FParamsSlabDetails
  { platformFee :: Maybe HighPrecMoney,
    sgst :: Maybe HighPrecMoney,
    cgst :: Maybe HighPrecMoney,
    currency :: Currency
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FParamsAmbulanceDetails = FParamsAmbulanceDetails
  { platformFee :: Maybe HighPrecMoney,
    sgst :: Maybe HighPrecMoney,
    cgst :: Maybe HighPrecMoney,
    distBasedFare :: HighPrecMoney,
    currency :: Currency
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FParamsRentalDetails = FParamsRentalDetails
  { timeBasedFare :: HighPrecMoney,
    distBasedFare :: HighPrecMoney,
    currency :: Currency,
    extraDistance :: Meters,
    distanceUnit :: DistanceUnit,
    extraDuration :: Seconds,
    deadKmFare :: HighPrecMoney
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

data FParamsInterCityDetails = FParamsInterCityDetails
  { timeFare :: HighPrecMoney,
    distanceFare :: HighPrecMoney,
    pickupCharge :: HighPrecMoney,
    currency :: Currency,
    extraDistanceFare :: HighPrecMoney,
    stateEntryPermitCharges :: Maybe HighPrecMoney,
    extraTimeFare :: HighPrecMoney
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

-- | A shared-route fare's parts. Priced for the run (the driver's fare: the run's distance and time, and the seats
-- sold, charged at least 'minSeats') or for one seat (the rider's fare: their leg, less the occupancy discount).
data FParamsSharedRouteDetails = FParamsSharedRouteDetails
  { distanceFare :: HighPrecMoney,
    timeFare :: HighPrecMoney,
    seatsFare :: HighPrecMoney,
    seatsCharged :: Int,
    occupancyDiscount :: HighPrecMoney,
    pricedForSeat :: Bool,
    currency :: Currency
  }
  deriving (Generic, Show, Eq, PrettyShow, FromJSON, ToJSON, ToSchema)

type FullFareParametersProgressiveDetails = (Id FareParameters, FParamsProgressiveDetails)

type FullFareParametersRentalDetails = (Id FareParameters, FParamsRentalDetails)

type FullFareParametersSharedRouteDetails = (Id FareParameters, FParamsSharedRouteDetails)

type FullFareParametersInterCityDetails = (Id FareParameters, FParamsInterCityDetails)

type FullFareParametersAmbulanceDetails = (Id FareParameters, FParamsAmbulanceDetails)

data FareParametersType = Progressive | Slab | Rental | InterCity | Ambulance | SharedRoute
  deriving stock (Show, Eq, Read, Ord, Generic)
  deriving anyclass (FromJSON, ToJSON)

$(mkBeamInstancesForEnum ''FareParametersType)

getFareParametersType :: FareParameters -> FareParametersType
getFareParametersType fareParams = case fareParams.fareParametersDetails of
  ProgressiveDetails _ -> Progressive
  SlabDetails _ -> Slab
  RentalDetails _ -> Rental
  InterCityDetails _ -> InterCity
  AmbulanceDetails _ -> Ambulance
  SharedRouteDetails _ -> SharedRoute
