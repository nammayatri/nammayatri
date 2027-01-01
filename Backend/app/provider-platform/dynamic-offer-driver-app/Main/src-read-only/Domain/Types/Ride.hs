{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.Ride where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import Data.Aeson
import qualified Domain.Types.Booking
import qualified Domain.Types.CancellationReason
import qualified Domain.Types.Common
import qualified Domain.Types.DriverGoHomeRequest
import qualified Domain.Types.FareParameters
import qualified Domain.Types.FarePolicy
import qualified Domain.Types.Location
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.RiderDetails
import qualified Domain.Types.SubscriptionPurchase
import qualified Domain.Types.VehicleVariant
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Maps
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Confidence
import qualified Kernel.Types.Id
import qualified Kernel.Types.Version
import Kernel.Utils.TH
import qualified Lib.Yudhishthira.Types
import qualified Safety.Domain.Types.Sos
import qualified SharedLogic.Type
import qualified Tools.Beam.UtilsTH

data Ride = Ride
  { backendAppVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    backendConfigVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    bapSettled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    billingCategory :: SharedLogic.Type.BillingCategory,
    bookingId :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    cancellationAdditionalInfo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationChargesOnCancel :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationConsequenceRowIdIfCancelled :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationDuesCommission :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationDuesCommissionTaxBreakup :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxBreakup,
    cancellationFaultRule :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationFaultVerdict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationFeeIfCancelled :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationFeeTaxIfCancelled :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationReasonCode :: Kernel.Prelude.Maybe Domain.Types.CancellationReason.CancellationReasonCode,
    cancelledBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargeableDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    clientBundleVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    clientConfigVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    clientDevice :: Kernel.Prelude.Maybe Kernel.Types.Version.Device,
    clientId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    clientSdkVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    cloudType :: Kernel.Prelude.Maybe Kernel.Types.Version.CloudType,
    collectedChargeableDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    collectedFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    collectedFareAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    commission :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    createdAt :: Kernel.Prelude.UTCTime,
    currency :: Kernel.Types.Common.Currency,
    deliveryFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    destinationReachedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    discountAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    distanceCalculationFailed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    distanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters,
    distanceUnit :: Kernel.Types.Common.DistanceUnit,
    driverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverCancellationPenaltyAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverCancellationPenaltyFeeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverCancellationPenaltyWaivedReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverDeviatedFromRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverDeviatedToTollRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverGoHomeRequestId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.DriverGoHomeRequest.DriverGoHomeRequest),
    driverGpsTurnedOff :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    enableFrequentLocationUpdates :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableOtpLessRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    endOdometerReading :: Kernel.Prelude.Maybe Domain.Types.Ride.OdometerReading,
    endOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enrouteToPickupAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    estimatedEndTimeRange :: Kernel.Prelude.Maybe Domain.Types.Ride.EstimatedEndTimeRange,
    estimatedTollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    estimatedTollIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    estimatedTollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    fare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    fareParametersId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FareParameters.FareParameters),
    finalFarePolicyId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FarePolicy.FarePolicy),
    fleetOwnerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    fromLocation :: Domain.Types.Location.Location,
    hasStops :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    insuredAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    integratedBppConfigId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isAdvanceBooking :: Kernel.Prelude.Bool,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isDriverSpecialLocWarrior :: Kernel.Prelude.Bool,
    isFreeRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isInsured :: Kernel.Prelude.Bool,
    isPetRide :: Kernel.Prelude.Bool,
    isPickupOrDestinationEdited :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    nudgeRideMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    numberOfDeviation :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    numberOfOsrmSnapToRoadCalls :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfSelfTuned :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfSnapToRoadCalls :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    offerDriverMessages :: Kernel.Prelude.Maybe Data.Aeson.Value,
    onlinePayment :: Kernel.Prelude.Bool,
    otp :: Kernel.Prelude.Text,
    passedThroughDestination :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    paymentCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentChargeBearer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupBehaviour :: Kernel.Prelude.Maybe Domain.Types.Ride.PickupBehaviour,
    pickupDarkSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pickupDistanceCalculationFailed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    pickupDropOutsideOfThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    pickupFaultSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    previousRideTripEndPos :: Kernel.Prelude.Maybe Kernel.External.Maps.LatLong,
    previousRideTripEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    reactBundleVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    recomputeReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referralFlagReason :: Kernel.Prelude.Maybe Domain.Types.RiderDetails.PayoutFlagReason,
    returnOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    returnStartedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideEndedBy :: Kernel.Prelude.Maybe Domain.Types.Ride.RideEndedBy,
    rideTags :: Kernel.Prelude.Maybe [Lib.Yudhishthira.Types.TagNameValue],
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeDeviatedAtRideEnd :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    safetyAlertTriggered :: Kernel.Prelude.Bool,
    scheduledAcceptanceMode :: Kernel.Prelude.Maybe Domain.Types.Ride.ScheduledAcceptanceMode,
    shortId :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride,
    sosId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos),
    startOdometerReading :: Kernel.Prelude.Maybe Domain.Types.Ride.OdometerReading,
    status :: Domain.Types.Ride.RideStatus,
    stops :: [Domain.Types.Location.Location],
    subscriptionPurchaseIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id Domain.Types.SubscriptionPurchase.SubscriptionPurchase],
    tipAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    toLocation :: Kernel.Prelude.Maybe Domain.Types.Location.Location,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollConfidence :: Kernel.Prelude.Maybe Kernel.Types.Confidence.Confidence,
    tollIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    trackingUrl :: Kernel.Types.Common.BaseUrl,
    traveledDistance :: Kernel.Types.Common.HighPrecMeters,
    tripCategory :: Domain.Types.Common.TripCategory,
    tripEndPos :: Kernel.Prelude.Maybe Kernel.External.Maps.LatLong,
    tripEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripStartPos :: Kernel.Prelude.Maybe Kernel.External.Maps.LatLong,
    tripStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    uiDistanceCalculationWithAccuracy :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    uiDistanceCalculationWithoutAccuracy :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleServiceTierAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleServiceTierSeatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleVariant :: Kernel.Prelude.Maybe Domain.Types.VehicleVariant.VehicleVariant
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data EstimatedEndTimeRange = EstimatedEndTimeRange {end :: Kernel.Prelude.UTCTime, start :: Kernel.Prelude.UTCTime} deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data OdometerReading = OdometerReading {fileId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile), value :: Kernel.Types.Common.Centesimal}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data PickupBehaviour
  = REACHED_PICKUP
  | PROGRESSING
  | DETOURING
  | STALLED
  | MOVING_AWAY
  | GPS_DARK
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RideEndedBy
  = Driver
  | Dashboard
  | CallBased
  | CronJob
  | Allocator
  | FleetOwner
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RideStatus
  = UPCOMING
  | NEW
  | INPROGRESS
  | COMPLETED
  | CANCELLED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ScheduledAcceptanceMode
  = AcceptedAsScheduled
  | AcceptedFromBroadcast
  | AssignedByOps
  | AssignedByFleetOwner
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''PickupBehaviour)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RideEndedBy)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RideStatus)

$(mkHttpInstancesForEnum ''RideStatus)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''ScheduledAcceptanceMode)
