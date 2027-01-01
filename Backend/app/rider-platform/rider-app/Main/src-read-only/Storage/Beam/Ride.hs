{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.Ride where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.RefundRequest
import qualified Domain.Types.Ride
import qualified Domain.Types.RideStatus
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.VehicleVariant
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import qualified Kernel.External.Payment.Interface.Types
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Confidence
import qualified Kernel.Types.Time
import qualified Kernel.Types.Version
import qualified SharedLogic.Type
import Tools.Beam.UtilsTH

data RideT f = RideT
  { acUpgradeCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    acUpgradeOffer :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    allowedEditLocationAttempts :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    allowedEditPickupLocationAttempts :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    assignedServiceTierName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    backendAppVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    backendConfigVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    billingCategory :: B.C f (Kernel.Prelude.Maybe SharedLogic.Type.BillingCategory),
    bookingId :: B.C f Kernel.Prelude.Text,
    bppRideId :: B.C f Kernel.Prelude.Text,
    cancellationChargesOnCancel :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    cancellationFeeIfCancelled :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    cancellationFeeImmediateCapture :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    cancellationFeeStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.Ride.CancellationFeeStatus),
    cancellationPaymentCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    cancellationPaymentChargeTaxBreakup :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    chargeableDistance :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters),
    chargeableDistanceValue :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance),
    clientBundleVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientConfigVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientManufacturer :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientModelName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientOsType :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Version.DeviceType),
    clientOsVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    clientSdkVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    cloudType :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Version.CloudType),
    collectedFare :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    collectedFareAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    collectedFareDiscount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    collectedFareTollPendingConfirmation :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    commission :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    destinationReachedAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    distanceUnit :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit),
    driverAccountId :: B.C f (Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.AccountId),
    driverAlternateNumberEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverAlternateNumberHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    driverArrivalStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.Ride.DriverArrivalStatus),
    driverArrivalTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    driverCallIdentity :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverImage :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverMobileCountryCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverMobileNumber :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverName :: B.C f Kernel.Prelude.Text,
    driverNumberEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    driverNumberHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    driverRating :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal),
    driverRegisteredAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    driversPreviousRideDropLat :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    driversPreviousRideDropLon :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    enableOtpLessRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    endOdometerReading :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal),
    endOtp :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    enrouteToPickupAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    estimatedEndTimeRangeEnd :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    estimatedEndTimeRangeStart :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    currency :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Currency),
    fare :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    favCount :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    feedbackSkipped :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    hasStops :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    id :: B.C f Kernel.Prelude.Text,
    insuredAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    isAlreadyFav :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isFreeRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isInsured :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isPetRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isSafetyPlus :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isTierUpgrade :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    merchantId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    offersFraudCheckFailureReason :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    onlinePayment :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    otp :: B.C f Kernel.Prelude.Text,
    paymentCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    paymentChargeBearer :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    paymentStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.Ride.PaymentStatus),
    pickupEtaLogicVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    pickupRouteCallCount :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    pickupSpeedInMPS :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    refundRequestStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestStatus),
    returnOtp :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    returnStartedAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    rideEndTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    rideRating :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    rideStartTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    rideTags :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    safetyCheckStatus :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    safetyJourneyStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.Ride.SosJourneyStatus),
    shortId :: B.C f Kernel.Prelude.Text,
    showDriversPreviousRideDropLoc :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    sosId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    startOdometerReading :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal),
    status :: B.C f Domain.Types.RideStatus.RideStatus,
    talkedWithDriver :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    tipAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    tollConfidence :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Confidence.Confidence),
    totalFare :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    trackingUrl :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    traveledDistance :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters),
    traveledDistanceValue :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance),
    updatedAt :: B.C f Kernel.Prelude.UTCTime,
    vehicleAge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Time.Months),
    vehicleColor :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    vehicleModel :: B.C f Kernel.Prelude.Text,
    vehicleNumber :: B.C f Kernel.Prelude.Text,
    vehicleServiceTierType :: B.C f (Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType),
    vehicleVariant :: B.C f Domain.Types.VehicleVariant.VehicleVariant,
    wasRideSafe :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)
  }
  deriving (Generic, B.Beamable)

instance B.Table RideT where
  data PrimaryKey RideT f = RideId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RideId . id

type Ride = RideT Identity

$(enableKVPG ''RideT ['id] [['bookingId], ['bppRideId], ['driverNumberHash], ['shortId]])

$(mkTableInstances ''RideT "ride")
