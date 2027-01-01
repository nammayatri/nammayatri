{-# LANGUAGE ApplicativeDo #-}

module Domain.Types.Extra.Ride where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Settlement as Settlement
import Data.Aeson
import qualified Domain.Types.FareBreakup
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.RefundRequest
import qualified Domain.Types.Ride
import qualified Domain.Types.RideStatus
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.VehicleVariant
import qualified Kernel.External.Maps as Maps
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Confidence
import qualified Kernel.Types.Id
import qualified Kernel.Types.Time
import qualified SharedLogic.Offer
import qualified SharedLogic.Type as SLT

-- Extra code goes here --
data EditLocation = EditLocation
  { gps :: Maps.LatLong,
    address :: DLA.LocationAddress
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- A toll amount the driver has sent for the rider to approve, while the ride is still in progress.
data TollChargeApprovalRequestRes = TollChargeApprovalRequestRes
  { tollNames :: Maybe [Kernel.Prelude.Text],
    amount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    requestedAt :: Kernel.Prelude.UTCTime,
    expiresAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data RideAPIEntity = RideAPIEntity
  { allowedEditLocationAttempts :: Kernel.Prelude.Int,
    allowedEditPickupLocationAttempts :: Kernel.Prelude.Int,
    cancellationFeeIfCancelled :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationFeeImmediateCapture :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    cancellationChargesOnCancel :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bppRideId :: Kernel.Types.Id.Id Domain.Types.Ride.BPPRide,
    chargeableRideDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters,
    chargeableRideDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    computedPrice :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    computedPriceWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    createdAt :: Kernel.Prelude.UTCTime,
    driverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverArrivalStatus :: Kernel.Prelude.Maybe Domain.Types.Ride.DriverArrivalStatus,
    enrouteToPickupAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    billingCategory :: SLT.BillingCategory,
    driverImage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    stopsInfo :: [DSI.StopInformation],
    driverNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverRatings :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    driverRegisteredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    endOdometerReading :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    endOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    isFreeRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    talkedWithDriver :: Kernel.Prelude.Bool,
    onlinePayment :: Kernel.Prelude.Bool,
    feedbackSkipped :: Kernel.Prelude.Bool,
    isPetRide :: Kernel.Prelude.Bool,
    rideEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideOtp :: Kernel.Prelude.Text,
    rideRating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rideStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    shortRideId :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride,
    startOdometerReading :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    status :: Domain.Types.RideStatus.RideStatus,
    tollConfidence :: Kernel.Prelude.Maybe Kernel.Types.Confidence.Confidence,
    traveledRideDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleAge :: Kernel.Prelude.Maybe Kernel.Types.Time.Months,
    vehicleColor :: Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleServiceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    vehicleVariant :: Domain.Types.VehicleVariant.VehicleVariant,
    favCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    isAlreadyFav :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    destinationReachedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    returnOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    returnStartedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    isSafetyPlus :: Kernel.Prelude.Bool,
    isInsured :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    insuredAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tipAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    -- | Collect payment: the latest fare snapshot the driver shared mid-ride and what the rider pays for it.
    -- Only while the ride is in progress and the driver has collected: the app shows it instead of the
    -- estimate; after the ride ends computedPriceWithCurrency (the final fare) is authoritative.
    collectedFareDetails :: Kernel.Prelude.Maybe CollectedFareAPIEntity,
    paymentStatus :: Domain.Types.Ride.PaymentStatus,
    refundRequestStatus :: Maybe Domain.Types.RefundRequest.RefundRequestStatus,
    cancellationFeeStatus :: Maybe Domain.Types.Ride.CancellationFeeStatus,
    selectedOffers :: Kernel.Prelude.Maybe SharedLogic.Offer.OffersRespAPIEntity,
    isTierUpgrade :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    assignedServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enableOtpLessRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    -- Rentals poll the full booking rather than the v2 status endpoint, so a pending toll approval
    -- has to be readable from here too. Mirrors BookingStatusAPIEntity.tollChargeApproval.
    tollChargeApproval :: Maybe TollChargeApprovalRequestRes,
    -- | AC upgrade on a non-AC ride; Nothing when AC can't be asked for and none was added.
    acUpgrade :: Maybe AcUpgradeAPIEntity,
    componentGrossMultipliers :: Maybe (FB.RideTaxRates Settlement.GrossMultiplier),
    taxRates :: Maybe Tax.RiderTaxRates
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | AC upgrade on a non-AC ride: whether the rider can ask for AC, and the fee once added.
data AcUpgradeAPIEntity = AcUpgradeAPIEntity
  { -- | Whether the rider can ask the driver for AC now: only while the ride is in progress, AC hasn't been added
    -- yet and no other change waits for the driver's answer. The app shows the option by this.
    available :: Bool,
    -- | Deprecated, use 'available'. The app was going to show the fee before the rider asks for AC. It now shows the
    -- fee only after the request API call, from that request's result ('acUpgradeCharge'). This is the fee as it was
    -- at assignment, so a slab fee can differ by the time the rider asks. Kept for apps that still read it.
    offer :: Maybe Kernel.Types.Common.PriceAPIEntity,
    -- | The AC fee on the fare, once the driver accepted.
    charge :: Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | Collect payment: the latest mid-ride fare snapshot the driver shared, and what the rider pays for it.
data CollectedFareAPIEntity = CollectedFareAPIEntity
  { -- | The fare if the ride ended at computedAt, before the offer discount.
    fare :: Kernel.Types.Common.PriceAPIEntity,
    -- | The lines that add up to 'fare', as the driver sees them (no discount or tip line).
    fareBreakup :: [Domain.Types.FareBreakup.FareBreakupAPIEntity],
    -- | Offer discount on 'fare'. Nothing: no discount.
    discount :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    -- | Tip the rider added to the ride, as it is now (not part of 'fare' or of the breakup lines).
    tip :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    -- | What the rider pays: 'fare' minus 'discount' plus 'tip'. The app shows this as the total.
    payable :: Kernel.Types.Common.PriceAPIEntity,
    -- | The toll in 'fare' awaits the rider's confirmation and may change at ride end.
    tollPendingConfirmation :: Kernel.Prelude.Bool,
    computedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
