{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.Booking where

import qualified Data.Aeson
import qualified Database.Beam as B
import qualified Domain.Types.Booking
import Domain.Types.Common ()
import qualified Domain.Types.Common
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.ParcelType
import qualified Domain.Types.Trip
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Common
import qualified Kernel.Utils.Common
import qualified Lib.Payment.Domain.Types.Offer
import qualified Lib.Types.SpecialLocation
import qualified SharedLogic.Type
import Tools.Beam.UtilsTH
import qualified Tools.Maps

data BookingT f = BookingT
  { addOnData :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    area :: B.C f (Kernel.Prelude.Maybe Lib.Types.SpecialLocation.Area),
    bapCity :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City),
    bapCountry :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.Country),
    bapId :: B.C f Kernel.Prelude.Text,
    bapUri :: B.C f Kernel.Prelude.Text,
    billingCategory :: B.C f (Kernel.Prelude.Maybe SharedLogic.Type.BillingCategory),
    bookingDeposit :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    bookingType :: B.C f Domain.Types.Booking.BookingType,
    businessEmailDomain :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    cancellationDuesCommission :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    cancellationDuesCommissionTaxBreakup :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    coinsRewardedOnGoldTierRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    commission :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    configInExperimentVersions :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    currency :: B.C f (Kernel.Prelude.Maybe Kernel.Utils.Common.Currency),
    customerLanguage :: B.C f (Kernel.Prelude.Maybe Tools.Maps.Language),
    disabilityTag :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    discountAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    displayBookingId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    distanceToPickup :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters),
    distanceUnit :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit),
    dqDurationToPickup :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Seconds),
    dynamicPricingLogicVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    emailDomain :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    estimateId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    estimatedCongestionCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    estimatedDistance :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Meters),
    estimatedDuration :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Seconds),
    estimatedFare :: B.C f Kernel.Types.Common.HighPrecMoney,
    estimatedStaticDuration :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Seconds),
    exotelDeclinedCallStatusReceivingTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    fareParametersId :: B.C f Kernel.Prelude.Text,
    fareSettlementType :: B.C f (Kernel.Prelude.Maybe Lib.Types.SpecialLocation.FareSettlementType),
    financeInvoiceId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    fixedPriceIncludedCharges :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    fixedPriceRedemptionMethod :: B.C f (Kernel.Prelude.Maybe Lib.Payment.Domain.Types.Offer.DriverRedemptionMethod),
    fromLocGeohash :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    fromLocationId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    hasStops :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    id :: B.C f Kernel.Prelude.Text,
    initiatedAs :: B.C f (Kernel.Prelude.Maybe Domain.Types.Trip.TripParty),
    insuredAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    integratedBppConfigId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    isAirConditioned :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isAutoAccepted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isDashboardRequest :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isInsured :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isPetRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isPickupOrDestinationEdited :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isReferredRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isSafetyPlus :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isScheduled :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isSpotRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    ledgerWriteMode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    maxEstimatedDistance :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    numberOfCabinBags :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    numberOfCheckInBags :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    numberOfLuggages :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    numberOfPassengers :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    numberShareConsent :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    parcelQuantity :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    parcelType :: B.C f (Kernel.Prelude.Maybe Domain.Types.ParcelType.ParcelType),
    paymentCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    paymentChargeBearer :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    paymentChargeDetails :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    paymentId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    paymentInstrument :: B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentInstrument),
    paymentMethodId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    paymentMode :: B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentMode),
    paymentStatus :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    paymentUrl :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    pickupGateId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    preferenceMatchScore :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    primaryExophone :: B.C f Kernel.Prelude.Text,
    providerId :: B.C f Kernel.Prelude.Text,
    quoteId :: B.C f Kernel.Prelude.Text,
    receiverId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    receiverName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    receiverPrimaryExophone :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    reconciliationStatus :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    returnTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    riderCallIdentity :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    riderId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    riderName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    roundTrip :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    routeCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    searchTryId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    selectedOfferId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    senderId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    senderName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    senderPrimaryExophone :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    specialLocationName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    specialLocationTag :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    specialZoneOtpCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    startTime :: B.C f Kernel.Prelude.UTCTime,
    status :: B.C f Domain.Types.Booking.BookingStatus,
    stopLocationId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    taxRates :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    toLocGeohash :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    toLocationId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    tollCharges :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    tollIds :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    tollNames :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    transactionId :: B.C f Kernel.Prelude.Text,
    tripCategory :: B.C f (Kernel.Prelude.Maybe Domain.Types.Common.TripCategory),
    tripId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    updatedAt :: B.C f Kernel.Prelude.UTCTime,
    vehicleVariant :: B.C f Domain.Types.Common.ServiceTierType,
    vehicleServiceTierAirConditioned :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    vehicleServiceTierName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    vehicleServiceTierSeatingCapacity :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)
  }
  deriving (Generic, B.Beamable)

instance B.Table BookingT where
  data PrimaryKey BookingT f = BookingId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = BookingId . id

type Booking = BookingT Identity

$(enableKVPG ''BookingT ['id] [['quoteId], ['specialZoneOtpCode], ['transactionId]])

$(mkTableInstances ''BookingT "booking")
