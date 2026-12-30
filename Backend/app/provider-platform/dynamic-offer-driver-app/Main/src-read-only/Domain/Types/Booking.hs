{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.Booking where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import qualified BecknV2.OnDemand.Settlement
import Data.Aeson
import qualified Domain.Types.AddOnConfig
import qualified Domain.Types.Common
import qualified Domain.Types.DeliveryPersonDetails
import qualified Domain.Types.Estimate
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.FareParameters
import qualified Domain.Types.Location
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPaymentMethod
import qualified Domain.Types.ParcelType
import qualified Domain.Types.RiderDetails
import qualified Domain.Types.SearchTry
import qualified Domain.Types.Trip
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.Common
import Kernel.Utils.TH
import qualified Lib.Payment.Domain.Types.Offer
import qualified Lib.Types.SpecialLocation
import qualified Lib.Yudhishthira.Types
import qualified SharedLogic.Type
import qualified Tools.Beam.UtilsTH
import qualified Tools.Maps

data Booking = Booking
  { addOnData :: [Domain.Types.AddOnConfig.AddOnData],
    area :: Kernel.Prelude.Maybe Lib.Types.SpecialLocation.Area,
    bapCity :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City,
    bapCountry :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.Country,
    bapId :: Kernel.Prelude.Text,
    bapUri :: Kernel.Prelude.Text,
    billingCategory :: SharedLogic.Type.BillingCategory,
    bookingDeposit :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bookingType :: Kernel.Prelude.Maybe Domain.Types.Booking.BookingType,
    businessEmailDomain :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationDuesCommission :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationDuesCommissionTaxBreakup :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxBreakup,
    coinsRewardedOnGoldTierRide :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    commission :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    configInExperimentVersions :: [Lib.Yudhishthira.Types.ConfigVersionMap],
    createdAt :: Kernel.Prelude.UTCTime,
    currency :: Kernel.Utils.Common.Currency,
    customerLanguage :: Kernel.Prelude.Maybe Tools.Maps.Language,
    disabilityTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    discountAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    displayBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    distanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    distanceUnit :: Kernel.Types.Common.DistanceUnit,
    dqDurationToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    dynamicPricingLogicVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    emailDomain :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    estimateId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Estimate.Estimate),
    estimatedCongestionCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    estimatedDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    estimatedStaticDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    exotelDeclinedCallStatusReceivingTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    fareParams :: Domain.Types.FareParameters.FareParameters,
    fareSettlementType :: Kernel.Prelude.Maybe Lib.Types.SpecialLocation.FareSettlementType,
    financeInvoiceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fixedPriceIncludedCharges :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    fixedPriceRedemptionMethod :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.Offer.DriverRedemptionMethod,
    fromLocGeohash :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromLocation :: Domain.Types.Location.Location,
    hasStops :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    initiatedAs :: Kernel.Prelude.Maybe Domain.Types.Trip.TripParty,
    insuredAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    integratedBppConfigId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isAutoAccepted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isDashboardRequest :: Kernel.Prelude.Bool,
    isInsured :: Kernel.Prelude.Bool,
    isPetRide :: Kernel.Prelude.Bool,
    isPickupOrDestinationEdited :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isReferredRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSafetyPlus :: Kernel.Prelude.Bool,
    isScheduled :: Kernel.Prelude.Bool,
    isSpotRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    ledgerWriteMode :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxEstimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    numberOfCabinBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCheckInBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfLuggages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfPassengers :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberShareConsent :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    parcelQuantity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    parcelType :: Kernel.Prelude.Maybe Domain.Types.ParcelType.ParcelType,
    paymentCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentChargeBearer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentChargeDetails :: Kernel.Prelude.Maybe BecknV2.OnDemand.Settlement.PaymentChargeDetails,
    paymentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentInstrument :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentInstrument,
    paymentMethodId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantPaymentMethod.MerchantPaymentMethod),
    paymentMode :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentMode,
    paymentStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupGateId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    preferenceMatchScore :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    primaryExophone :: Kernel.Prelude.Text,
    providerId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    quoteId :: Kernel.Prelude.Text,
    receiverDetails :: Kernel.Prelude.Maybe Domain.Types.DeliveryPersonDetails.DeliveryPersonDetails,
    reconciliationStatus :: Kernel.Prelude.Maybe Data.Aeson.Value,
    returnTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    riderCallIdentity :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RiderDetails.RiderDetails),
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    roundTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    searchTryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.SearchTry.SearchTry),
    selectedOfferId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderDetails :: Kernel.Prelude.Maybe Domain.Types.DeliveryPersonDetails.DeliveryPersonDetails,
    specialLocationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    specialLocationTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    specialZoneOtpCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    startTime :: Kernel.Prelude.UTCTime,
    status :: Domain.Types.Booking.BookingStatus,
    stopLocationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Location.Location),
    stops :: [Domain.Types.Location.Location],
    taxRates :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.DriverTaxRates,
    toLocGeohash :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    toLocation :: Kernel.Prelude.Maybe Domain.Types.Location.Location,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    transactionId :: Kernel.Prelude.Text,
    tripCategory :: Domain.Types.Common.TripCategory,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleServiceTier :: Domain.Types.Common.ServiceTierType,
    vehicleServiceTierAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    vehicleServiceTierName :: Kernel.Prelude.Text,
    vehicleServiceTierSeatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data BookingStatus
  = NEW
  | TRIP_ASSIGNED
  | COMPLETED
  | CANCELLED
  | REALLOCATED
  | RESCHEDULED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data BookingType
  = SpecialZoneBooking
  | NormalBooking
  | NudgeRide
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''BookingStatus)

$(mkHttpInstancesForEnum ''BookingStatus)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''BookingType)
