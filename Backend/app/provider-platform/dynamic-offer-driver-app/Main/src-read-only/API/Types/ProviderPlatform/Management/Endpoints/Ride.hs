{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Ride where

import qualified Beckn.Types.Core.Taxi.Common.PaymentInstrument
import qualified Dashboard.Common
import qualified Dashboard.Common.Booking
import qualified Dashboard.Common.Ride
import qualified Dashboard.Common.RideDebug
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.Ticket.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.PayoutRequest
import qualified Lib.Yudhishthira.Types
import qualified Safety.Domain.Types.Sos
import Servant
import Servant.Client

data ActualRoute = ActualRoute
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    timestamp :: Kernel.Prelude.UTCTime,
    accuracy :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    rideStatus :: Kernel.Prelude.Maybe Status
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPBookingDebug = BPPBookingDebug
  { id :: Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Text,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    riderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    specialZoneOtpCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    searchTryId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPDriverQuoteDebug = BPPDriverQuoteDebug
  { id :: Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    validTill :: Kernel.Prelude.UTCTime,
    distanceToPickup :: Kernel.Types.Common.Meters,
    durationToPickup :: Kernel.Types.Common.Seconds,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPEstimateDebug = BPPEstimateDebug
  { id :: Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Text,
    vehicleServiceTier :: Kernel.Prelude.Text,
    minFare :: Kernel.Types.Common.HighPrecMoney,
    maxFare :: Kernel.Types.Common.HighPrecMoney,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPRideDebug = BPPRideDebug
  { id :: Kernel.Prelude.Text,
    shortId :: Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Text,
    otp :: Kernel.Prelude.Text,
    endOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tripStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    chargeableDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    distanceCalculationFailed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    rideEndedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPSearchRequestDebug = BPPSearchRequestDebug
  { id :: Kernel.Prelude.Text,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    estimatedDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    autoAssignEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPSearchTryDebug = BPPSearchTryDebug
  { id :: Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    vehicleServiceTier :: Kernel.Prelude.Text,
    searchRepeatCounter :: Kernel.Prelude.Int,
    searchRepeatType :: Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    validTill :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BPPSideDebug = BPPSideDebug
  { searchRequest :: Kernel.Prelude.Maybe BPPSearchRequestDebug,
    searchTries :: [BPPSearchTryDebug],
    estimates :: [BPPEstimateDebug],
    driverQuotes :: [BPPDriverQuoteDebug],
    booking :: Kernel.Prelude.Maybe BPPBookingDebug,
    ride :: Kernel.Prelude.Maybe BPPRideDebug
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BookingStatus
  = UPCOMING
  | UPCOMING_6HRS
  | ONGOING
  | ONGOING_6HRS
  | COMPLETED
  | CANCELLED
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CancellationSource
  = ByUser
  | ByDriver
  | ByMerchant
  | ByAllocator
  | ByApplication
  | ByFleetOwner
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CrossReferenceIds = CrossReferenceIds
  { transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bapSearchRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppSearchRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bapBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bapRideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppRideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideShortId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeprecatedTripCategory
  = OneWay
  | Rental
  | RideShare
  | InterCity
  | CrossCity
  | Ambulance
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DestinationEditInfo = DestinationEditInfo
  { bookingUpdateRequestId :: Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    validTill :: Kernel.Prelude.UTCTime,
    previousDropLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    newDropLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    driverLocationAtEdit :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    oldEstimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    oldMaxEstimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    maxEstimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    oldEstimatedFare :: Kernel.Types.Common.PriceAPIEntity,
    estimatedFare :: Kernel.Types.Common.PriceAPIEntity,
    estimatedDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    snapToRoadFailed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    oldFareParamsId :: Kernel.Prelude.Text,
    fareParamsId :: Kernel.Prelude.Text,
    farePolicyId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverEdaKafka = DriverEdaKafka
  { driver_id :: Kernel.Prelude.String,
    rid :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    ts :: Kernel.Prelude.String,
    acc :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    rideStatus :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    mid :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    updated_at :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    created_at :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    on_ride :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    active :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    partition_date :: Kernel.Prelude.String,
    date :: Kernel.Prelude.String
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EditDestinationRoute = EditDestinationRoute {requestedWaypoints :: [Kernel.External.Maps.Types.LatLong], call :: MapsRouteCall}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsAmbulanceDetails = FParamsAmbulanceDetails
  { platformFee :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    sgst :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    cgst :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    distBasedFare :: Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsInterCityDetails = FParamsInterCityDetails
  { timeFare :: Kernel.Types.Common.PriceAPIEntity,
    distanceFare :: Kernel.Types.Common.PriceAPIEntity,
    pickupCharge :: Kernel.Types.Common.PriceAPIEntity,
    extraDistanceFare :: Kernel.Types.Common.PriceAPIEntity,
    extraTimeFare :: Kernel.Types.Common.PriceAPIEntity,
    stateEntryPermitCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsProgressiveDetails = FParamsProgressiveDetails
  { deadKmFare :: Kernel.Types.Common.Money,
    extraKmFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    deadKmFareWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    extraKmFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rideDurationFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsRentalDetails = FParamsRentalDetails
  { deadKmFare :: Kernel.Types.Common.PriceAPIEntity,
    timeFare :: Kernel.Types.Common.PriceAPIEntity,
    distanceFare :: Kernel.Types.Common.PriceAPIEntity,
    extraDistance :: Kernel.Types.Common.Meters,
    extraDistanceWithUnit :: Kernel.Types.Common.Distance,
    extraDuration :: Kernel.Types.Common.Seconds
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsSharedRouteDetails = FParamsSharedRouteDetails
  { distanceFare :: Kernel.Types.Common.PriceAPIEntity,
    timeFare :: Kernel.Types.Common.PriceAPIEntity,
    seatsFare :: Kernel.Types.Common.PriceAPIEntity,
    seatsCharged :: Kernel.Prelude.Int,
    occupancyDiscount :: Kernel.Types.Common.PriceAPIEntity,
    pricedForSeat :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FParamsSlabDetails = FParamsSlabDetails
  { platformFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    platformFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    sgstWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    cgstWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareBreakUp = FareBreakUp
  { driverSelectedFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    customerExtraFee :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    serviceCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    govtCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    baseFare :: Kernel.Types.Common.Money,
    waitingCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    rideExtraTimeFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    nightShiftCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    driverSelectedFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    customerExtraFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    serviceChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    govtChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    baseFareWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    waitingChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rideExtraTimeFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    nightShiftChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    nightShiftRateIfApplies :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    fareParametersDetails :: FareParametersDetails,
    customerCancellationDues :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    congestionCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    parkingCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    customerCancellationDuesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    tollChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    congestionChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    parkingChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    tollFareTaxWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    discountWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    negotiatedFareDeltaWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    schedulingChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    petChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    luggageChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    stopChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    priorityChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    addOnChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    driverAllowanceWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    airportConvenienceFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    insuranceChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    returnFeeChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    boothChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rideEditChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    cardChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    paymentProcessingFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    paymentProcessingFeeTaxWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    parkingChargeTaxWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    conditionalChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    customerGateFeesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    negativeFareAdjustmentWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    businessDiscountWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    personalDiscountWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    waitingChargePerMin :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    freeWaitingTimeInMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareBreakUpRes = FareBreakUpRes {estimatedFareBreakUp :: Kernel.Prelude.Maybe FareBreakUp, actualFareBreakUp :: Kernel.Prelude.Maybe FareBreakUp}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FareBreakUpRes where
  hideSecrets = Kernel.Prelude.identity

data FareParametersDetails
  = ProgressiveDetails FParamsProgressiveDetails
  | SlabDetails FParamsSlabDetails
  | RentalDetails FParamsRentalDetails
  | InterCityDetails FParamsInterCityDetails
  | AmbulanceDetails FParamsAmbulanceDetails
  | SharedRouteDetails FParamsSharedRouteDetails
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FlowStage
  = BAP_SEARCH_CREATED
  | BPP_SEARCH_RECEIVED
  | BPP_ESTIMATES_CREATED
  | BAP_ON_SEARCH_RECEIVED
  | BAP_SELECT_SENT
  | BPP_DRIVER_SEARCH_STARTED
  | BPP_DRIVER_QUOTES_RECEIVED
  | BAP_ON_SELECT_RECEIVED
  | BAP_INIT_SENT
  | BPP_BOOKING_CREATED
  | BAP_ON_INIT_RECEIVED
  | BAP_CONFIRM_SENT
  | BPP_CONFIRM_PROCESSED
  | BAP_ON_CONFIRM_RECEIVED
  | BPP_RIDE_STARTED
  | BAP_RIDE_STARTED
  | BPP_RIDE_COMPLETED
  | BAP_RIDE_COMPLETED
  | FLOW_CANCELLED
  | FLOW_UNKNOWN
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FlowStageEntry = FlowStageEntry {stage :: FlowStage, status :: FlowStageStatus, timestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, detail :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FlowStageStatus
  = STAGE_DONE
  | STAGE_CURRENT
  | STAGE_PENDING
  | STAGE_FAILED
  | STAGE_SKIPPED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LocationAPIEntity = LocationAPIEntity
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    street :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    country :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    building :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    areaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MapsRouteCall = MapsRouteCall {apiName :: Kernel.Prelude.Text, provider :: Kernel.Prelude.Text, calledAt :: Kernel.Prelude.UTCTime, routes :: [MapsRouteOption]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MapsRouteOption = MapsRouteOption {distanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int, durationSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int, points :: [Kernel.External.Maps.Types.LatLong]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MultipleRideCancelItem = MultipleRideCancelItem {rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride, reasonCode :: Dashboard.Common.Booking.CancellationReasonCode, additionalInfo :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype MultipleRideCancelReq = MultipleRideCancelReq {rides :: [MultipleRideCancelItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MultipleRideCancelReq where
  hideSecrets = Kernel.Prelude.identity

type MultipleRideCancelResp = Dashboard.Common.Ride.MultipleRideSyncResp

data MultipleRideData = MultipleRideData {rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride, newStatus :: RideStatus, message :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MultipleRideEndItem = MultipleRideEndItem {rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride, point :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype MultipleRideEndReq = MultipleRideEndReq {rides :: [MultipleRideEndItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MultipleRideEndReq where
  hideSecrets = Kernel.Prelude.identity

type MultipleRideEndResp = Dashboard.Common.Ride.MultipleRideSyncResp

newtype MultipleRideSyncReq = MultipleRideSyncReq {rideIds :: [Kernel.Types.Id.Id Dashboard.Common.Ride]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MultipleRideSyncReq where
  hideSecrets = Kernel.Prelude.identity

newtype MultipleRideSyncRes = MultipleRideSyncRes {list :: [Kernel.Prelude.Either Kernel.Prelude.Text MultipleRideData]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MultipleRideSyncRes where
  hideSecrets = Kernel.Prelude.identity

data NearbyResp = NearbyResp {nearbyDriverCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int, nearbyCustomerCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentCollector
  = BAP
  | BPP
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data PaymentMode
  = CASH
  | ONLINE
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data PickupEditInfo = PickupEditInfo {editedAt :: Kernel.Prelude.UTCTime, previousPickupLocation :: Kernel.Prelude.Maybe LocationAPIEntity, newPickupLocation :: Kernel.Prelude.Maybe LocationAPIEntity}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideCallCountRes = RideCallCountRes {rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride, callCount :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideDetailGroup
  = SAFETY
  | TAX
  | FLEET_INFO
  | BUYER_APP
  | PAYMENT
  | SPECIAL_LOCATIONS
  | DRIVER_INFO
  | TRIP
  | FINANCE
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data RideEstimatedRouteRes = RideEstimatedRouteRes
  { transactionId :: Kernel.Prelude.Text,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    calls :: [MapsRouteCall],
    editDestinations :: [EditDestinationRoute]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideEstimatedRouteRes where
  hideSecrets = Kernel.Prelude.identity

data RideEvidenceFileRes = RideEvidenceFileRes {evidenceId :: Kernel.Prelude.Text, content :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideEvidenceItem = RideEvidenceItem
  { id :: Kernel.Prelude.Text,
    fileId :: Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideStatus :: RideStatus,
    fileStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    isHidden :: Kernel.Prelude.Bool,
    hiddenAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    hiddenBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    hiddenReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    thumbnailUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    imageUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    urlsExpireAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideEvidenceListRes = RideEvidenceListRes {evidence :: [RideEvidenceItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideFinanceInfoChargeGroup = RideFinanceInfoChargeGroup
  { key :: Kernel.Prelude.Text,
    title :: Domain.Types.TranslationKey.TranslatedText,
    estimated :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    actual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rows :: [RideFinanceInfoChargeRow]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideFinanceInfoChargeRow = RideFinanceInfoChargeRow
  { key :: Kernel.Prelude.Text,
    title :: Domain.Types.TranslationKey.TranslatedText,
    estimated :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    actual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideFinanceInfoFare = RideFinanceInfoFare
  { fareBeforeDiscountEstimated :: Kernel.Types.Common.PriceAPIEntity,
    discountEstimated :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    grossEstimated :: Kernel.Types.Common.PriceAPIEntity,
    fareBeforeDiscountActual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    discountActual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    grossActual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    netEstimated :: Kernel.Types.Common.PriceAPIEntity,
    netActual :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    amountToCollectInCash :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    amountToBeSettledOnline :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideFinanceInfoRes = RideFinanceInfoRes {fare :: RideFinanceInfoFare, charges :: [RideFinanceInfoChargeGroup]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideFinanceInfoRes where
  hideSecrets = Kernel.Prelude.identity

data RideFlowDebugRes = RideFlowDebugRes
  { currentStage :: FlowStage,
    tripCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeline :: [FlowStageEntry],
    bapData :: Kernel.Prelude.Maybe Dashboard.Common.RideDebug.BAPSideDebug,
    bppData :: Kernel.Prelude.Maybe BPPSideDebug,
    crossReferenceIds :: CrossReferenceIds,
    issues :: [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideFlowDebugRes where
  hideSecrets = Kernel.Prelude.identity

data RideInfo = RideInfo
  { rideShortId :: Kernel.Types.Id.ShortId Dashboard.Common.Ride,
    customerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerPhoneNo :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Text,
    status :: BookingStatus,
    rideCreatedAt :: Kernel.Prelude.UTCTime,
    pickupLocationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLocationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLocationStreet :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationCity :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationState :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationCountry :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationBuilding :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationAreaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLocationArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropLocationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropLocationStreet :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationCity :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationState :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationCountry :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationBuilding :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationAreaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLocationArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    fareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    personId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    classification :: Kernel.External.Ticket.Interface.Types.Classification
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToSchema)

data RideInfoRes = RideInfoRes
  { rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride,
    customerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerPhoneNo :: Kernel.Prelude.Text,
    customerCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideOtp :: Kernel.Prelude.Text,
    customerPickupLocation :: LocationAPIEntity,
    customerDropLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    actualDropLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    isDestinationEdited :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    driverName :: Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Text,
    driverStartLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    driverCurrentLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    rideBookingTime :: Kernel.Prelude.UTCTime,
    estimatedDriverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    actualDriverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripCategory :: DeprecatedTripCategory,
    tripCategoryV2 :: Domain.Types.TripCategory,
    scheduledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideDistanceEstimated :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    rideDistanceActual :: Kernel.Types.Common.Meters,
    chargeableDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    maxEstimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    rideDistanceEstimatedWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    rideDistanceActualWithUnit :: Kernel.Types.Common.Distance,
    chargeableDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    maxEstimatedDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    estimatedRideDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    pickupDropOutsideOfThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    estimatedFare :: Kernel.Types.Common.Money,
    actualFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    driverOfferedFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    estimatedFareWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    actualFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    driverOfferedFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    pickupDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    rideDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    bookingStatus :: BookingStatus,
    cancelledTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cancelledBy :: Kernel.Prelude.Maybe CancellationSource,
    cancellationReason :: Kernel.Prelude.Maybe Dashboard.Common.Booking.CancellationReasonCode,
    driverInitiatedCallCount :: Kernel.Prelude.Int,
    bookingToRideStartDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    distanceCalculationFailed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverDeviatedFromRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleVariant :: Kernel.Prelude.Maybe Dashboard.Common.VehicleVariant,
    vehicleServiceTierName :: Domain.Types.TranslationKey.TranslatedText,
    nextStopLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    lastStopLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    stopInformation :: Kernel.Prelude.Maybe [StopInformation],
    endOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mbDefaultServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideCity :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideCreatedAt :: Kernel.Prelude.UTCTime,
    rideStatus :: RideStatus,
    roundTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    deliveryParcelImageId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    estimatedReservedDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    isPetRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    cancellationPenaltyAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationPenaltyWaivedReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    grossRideValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    platformFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    platformFeeGst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    subscriptionOffsetAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    incentivesAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstApplicableFlag :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    gstRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    gstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    igstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tdsApplicableFlag :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    tdsAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    netPayableToDriver :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    netPlatformRevenue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentReferenceInternal :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    walletTransactions :: [WalletTransactionItem],
    invoiceIds :: [Kernel.Prelude.Text],
    badge :: [Domain.Types.TranslationKey.TranslatedText],
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    estimatedTollInfo :: Kernel.Prelude.Maybe [TollInfoAPIEntity],
    actualTollInfo :: Kernel.Prelude.Maybe [TollInfoAPIEntity],
    actualPickupLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    isScheduled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    bapId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bapName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentCollectedBy :: Kernel.Prelude.Maybe PaymentCollector,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sosId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sosStatus :: Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosStatus,
    sosCreatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    sosTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    safetyAlertTriggered :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    plannedPickupSpecialLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    plannedDropSpecialLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actualPickupSpecialLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actualDropSpecialLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    recomputeReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passedThroughDestination :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    finalFarePolicyId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    estimatedStaticDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    pickupEdits :: Kernel.Prelude.Maybe [PickupEditInfo],
    destinationEdits :: Kernel.Prelude.Maybe [DestinationEditInfo]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideListItem = RideListItem
  { rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride,
    rideShortId :: Kernel.Types.Id.ShortId Dashboard.Common.Ride,
    displayBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerPhoneNo :: Kernel.Prelude.Text,
    customerCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripCategory :: DeprecatedTripCategory,
    tripCategoryV2 :: Domain.Types.TripCategory,
    vehicleNo :: Kernel.Prelude.Text,
    fareDiff :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    fareDiffWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    fareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    estimatedFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rideDistanceEstimatedWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    rideDistanceActualWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    paymentInstrument :: Kernel.Prelude.Maybe Beckn.Types.Core.Taxi.Common.PaymentInstrument.PaymentInstrument,
    bookingStatus :: BookingStatus,
    rideCreatedAt :: Kernel.Prelude.UTCTime,
    customerPickupLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    customerDropLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    payoutRequestId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PayoutRequest.PayoutRequest),
    vehicleManufacturer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideTags :: Kernel.Prelude.Maybe [Lib.Yudhishthira.Types.TagNameValue],
    invoiceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver),
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverDeviatedFromRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    hasSos :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    sosStatus :: Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosStatus,
    safetyAlertTriggered :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    gstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tdsAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideListItemV2 = RideListItemV2
  { rideId :: Kernel.Types.Id.Id Dashboard.Common.Ride,
    rideShortId :: Kernel.Types.Id.ShortId Dashboard.Common.Ride,
    driverName :: Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideStatus :: RideStatus,
    rideCreatedAt :: Kernel.Prelude.UTCTime,
    cancelledBy :: Kernel.Prelude.Maybe CancellationSource,
    cancellationReasonCode :: Kernel.Prelude.Maybe Dashboard.Common.Booking.CancellationReasonCode
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideListRes = RideListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, rides :: [RideListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideListResV2 = RideListResV2 {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, rides :: [RideListItemV2]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype RideRouteRes = RideRouteRes {actualRoute :: [ActualRoute]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideRouteRes where
  hideSecrets = Kernel.Prelude.identity

data RideSnappedRouteRes = RideSnappedRouteRes {batches :: [SnapBatch], distanceFailures :: [SnapDistanceFailure], approxRoute :: Kernel.Prelude.Maybe MapsRouteCall}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideSnappedRouteRes where
  hideSecrets = Kernel.Prelude.identity

data RideStatus
  = RIDE_UPCOMING
  | RIDE_NEW
  | RIDE_INPROGRESS
  | RIDE_COMPLETED
  | RIDE_CANCELLED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data RideSyncRes = RideSyncRes {newStatus :: RideStatus, message :: Kernel.Prelude.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RideSyncRes where
  hideSecrets = Kernel.Prelude.identity

data SetRideEvidenceVisibilityReq = SetRideEvidenceVisibilityReq {isHidden :: Kernel.Prelude.Bool, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SetRideEvidenceVisibilityReq where
  hideSecrets = Kernel.Prelude.identity

data SnapAttempt = SnapAttempt {provider :: Kernel.Prelude.Text, reason :: SnapRejectReason, confidence :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SnapBatch = SnapBatch {rideStatus :: Status, calledAt :: Kernel.Prelude.UTCTime, inputPoints :: [Kernel.External.Maps.Types.LatLong], snapped :: Kernel.Prelude.Maybe SnappedResult}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SnapDistanceFailure = SnapDistanceFailure {rideStatus :: Status, calledAt :: Kernel.Prelude.UTCTime, attempts :: [SnapAttempt]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SnapRejectReason
  = LOW_CONFIDENCE
  | POINTS_TOO_FAR_APART
  | END_TOO_FAR
  | SPLIT_ROUTE
  | CALL_FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SnappedResult = SnappedResult {provider :: Kernel.Prelude.Text, distanceMeters :: Kernel.Prelude.Int, snappedPoints :: [Kernel.External.Maps.Types.LatLong]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Status
  = ON_RIDE
  | ON_PICKUP
  | IDLE
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StopInformation = StopInformation
  { stopId :: Kernel.Prelude.Text,
    stopLocId :: Kernel.Prelude.Text,
    stopOrder :: Kernel.Prelude.Int,
    waitingTimeStart :: Kernel.Prelude.UTCTime,
    waitingTimeEnd :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    stopStartLatLng :: Kernel.External.Maps.Types.LatLong,
    stopEndLatLng :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype TicketRideListRes = TicketRideListRes {rides :: [RideInfo]}
  deriving stock (Show, Generic)
  deriving anyclass (ToSchema)

data TollInfoAPIEntity = TollInfoAPIEntity {id :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WaiverRideCancellationPenaltyReq = WaiverRideCancellationPenaltyReq {reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletTransactionItem = WalletTransactionItem {ledgerEntryId :: Kernel.Prelude.Text, referenceType :: Kernel.Prelude.Text, amount :: Kernel.Types.Common.HighPrecMoney, createdAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "ride" :> (GetRideAgentList :<|> (GetRideListHelper :<|> (GetRideListV2Helper :<|> (PostRideEndMultipleHelper :<|> (PostRideCancelMultipleHelper :<|> (GetRideInfo :<|> (GetRideFinanceInfo :<|> (GetRideEvidence :<|> (GetRideEvidenceFile :<|> (PostRideEvidenceVisibilityHelper :<|> (PostRideSync :<|> (PostRideSyncMultiple :<|> (PostRideRoute :<|> (GetRideEstimatedRoute :<|> (GetRideSnappedRoute :<|> (GetRideKaptureList :<|> (GetRideFareBreakUp :<|> (PostRideWaiverRideCancellationPenalty :<|> (GetRideNearby :<|> (GetRideCallCount :<|> GetRideFlowDebug))))))))))))))))))))

type GetRideAgentList =
  "agent"
    :> ( "list"
           :> ( QueryParam "bookingStatus" BookingStatus
                  :> ( QueryParam "currency" Kernel.Types.Common.Currency
                         :> ( QueryParam
                                "customerPhoneNo"
                                Kernel.Prelude.Text
                                :> ( QueryParam "driverPhoneNo" Kernel.Prelude.Text
                                       :> ( QueryParam "from" Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "rideShortId"
                                                                   (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                                   :> ( QueryParam
                                                                          "to"
                                                                          Kernel.Prelude.UTCTime
                                                                          :> ( QueryParam
                                                                                 "vehicleNo"
                                                                                 Kernel.Prelude.Text
                                                                                 :> Get
                                                                                      '[JSON]
                                                                                      RideListRes
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetRideList =
  "list"
    :> ( QueryParam "bookingStatus" BookingStatus
           :> ( QueryParam "currency" Kernel.Types.Common.Currency
                  :> ( QueryParam
                         "customerCountryCode"
                         Kernel.Prelude.Text
                         :> ( QueryParam "customerPhoneNo" Kernel.Prelude.Text
                                :> ( QueryParam "detailGroups" [RideDetailGroup]
                                       :> ( QueryParam
                                              "driverCountryCode"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "driverId"
                                                     (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                                     :> ( QueryParam
                                                            "driverPhoneNo"
                                                            Kernel.Prelude.Text
                                                            :> ( QueryParam
                                                                   "fleetOwnerId"
                                                                   Kernel.Prelude.Text
                                                                   :> ( QueryParam
                                                                          "from"
                                                                          Kernel.Prelude.UTCTime
                                                                          :> ( QueryParam
                                                                                 "fromAmount"
                                                                                 Kernel.Types.Common.HighPrecMoney
                                                                                 :> ( QueryParam
                                                                                        "hasSos"
                                                                                        Kernel.Prelude.Bool
                                                                                        :> ( QueryParam
                                                                                               "limit"
                                                                                               Kernel.Prelude.Int
                                                                                               :> ( QueryParam
                                                                                                      "offset"
                                                                                                      Kernel.Prelude.Int
                                                                                                      :> ( QueryParam
                                                                                                             "paymentCollectedBy"
                                                                                                             PaymentCollector
                                                                                                             :> ( QueryParam
                                                                                                                    "paymentMode"
                                                                                                                    PaymentMode
                                                                                                                    :> ( QueryParam
                                                                                                                           "rideId"
                                                                                                                           (Kernel.Types.Id.Id Dashboard.Common.Ride)
                                                                                                                           :> ( QueryParam
                                                                                                                                  "rideShortId"
                                                                                                                                  (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                                                                                                  :> ( QueryParam
                                                                                                                                         "to"
                                                                                                                                         Kernel.Prelude.UTCTime
                                                                                                                                         :> ( QueryParam
                                                                                                                                                "toAmount"
                                                                                                                                                Kernel.Types.Common.HighPrecMoney
                                                                                                                                                :> ( QueryParam
                                                                                                                                                       "vehicleNo"
                                                                                                                                                       Kernel.Prelude.Text
                                                                                                                                                       :> Get
                                                                                                                                                            '[JSON]
                                                                                                                                                            RideListRes
                                                                                                                                                   )
                                                                                                                                            )
                                                                                                                                     )
                                                                                                                              )
                                                                                                                       )
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetRideListHelper =
  Capture "requestorId" Kernel.Prelude.Text
    :> ( "list"
           :> ( QueryParam "bookingStatus" BookingStatus
                  :> ( QueryParam
                         "currency"
                         Kernel.Types.Common.Currency
                         :> ( QueryParam "customerCountryCode" Kernel.Prelude.Text
                                :> ( QueryParam
                                       "customerPhoneNo"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "detailGroups"
                                              [RideDetailGroup]
                                              :> ( QueryParam
                                                     "driverCountryCode"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "driverId"
                                                            (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                                            :> ( QueryParam
                                                                   "driverPhoneNo"
                                                                   Kernel.Prelude.Text
                                                                   :> ( QueryParam
                                                                          "fleetOwnerId"
                                                                          Kernel.Prelude.Text
                                                                          :> ( QueryParam
                                                                                 "from"
                                                                                 Kernel.Prelude.UTCTime
                                                                                 :> ( QueryParam
                                                                                        "fromAmount"
                                                                                        Kernel.Types.Common.HighPrecMoney
                                                                                        :> ( QueryParam
                                                                                               "hasSos"
                                                                                               Kernel.Prelude.Bool
                                                                                               :> ( QueryParam
                                                                                                      "limit"
                                                                                                      Kernel.Prelude.Int
                                                                                                      :> ( QueryParam
                                                                                                             "offset"
                                                                                                             Kernel.Prelude.Int
                                                                                                             :> ( QueryParam
                                                                                                                    "paymentCollectedBy"
                                                                                                                    PaymentCollector
                                                                                                                    :> ( QueryParam
                                                                                                                           "paymentMode"
                                                                                                                           PaymentMode
                                                                                                                           :> ( QueryParam
                                                                                                                                  "rideId"
                                                                                                                                  (Kernel.Types.Id.Id Dashboard.Common.Ride)
                                                                                                                                  :> ( QueryParam
                                                                                                                                         "rideShortId"
                                                                                                                                         (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                                                                                                         :> ( QueryParam
                                                                                                                                                "to"
                                                                                                                                                Kernel.Prelude.UTCTime
                                                                                                                                                :> ( QueryParam
                                                                                                                                                       "toAmount"
                                                                                                                                                       Kernel.Types.Common.HighPrecMoney
                                                                                                                                                       :> ( QueryParam
                                                                                                                                                              "vehicleNo"
                                                                                                                                                              Kernel.Prelude.Text
                                                                                                                                                              :> Get
                                                                                                                                                                   '[JSON]
                                                                                                                                                                   RideListRes
                                                                                                                                                          )
                                                                                                                                                   )
                                                                                                                                            )
                                                                                                                                     )
                                                                                                                              )
                                                                                                                       )
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetRideListV2 =
  "listV2"
    :> ( QueryParam "currency" Kernel.Types.Common.Currency
           :> ( QueryParam "customerPhoneNo" Kernel.Prelude.Text
                  :> ( QueryParam
                         "driverId"
                         (Kernel.Types.Id.Id Dashboard.Common.Driver)
                         :> ( QueryParam "driverPhoneNo" Kernel.Prelude.Text
                                :> ( QueryParam
                                       "fleetOwnerId"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "from"
                                              Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "fromAmount"
                                                     Kernel.Types.Common.HighPrecMoney
                                                     :> ( QueryParam
                                                            "limit"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "offset"
                                                                   Kernel.Prelude.Int
                                                                   :> ( QueryParam
                                                                          "paymentMode"
                                                                          PaymentMode
                                                                          :> ( QueryParam
                                                                                 "rideId"
                                                                                 (Kernel.Types.Id.Id Dashboard.Common.Ride)
                                                                                 :> ( QueryParam
                                                                                        "rideShortId"
                                                                                        (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                                                        :> ( QueryParam
                                                                                               "rideStatus"
                                                                                               RideStatus
                                                                                               :> ( QueryParam
                                                                                                      "to"
                                                                                                      Kernel.Prelude.UTCTime
                                                                                                      :> ( QueryParam
                                                                                                             "toAmount"
                                                                                                             Kernel.Types.Common.HighPrecMoney
                                                                                                             :> Get
                                                                                                                  '[JSON]
                                                                                                                  RideListResV2
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetRideListV2Helper =
  Capture "requestorId" Kernel.Prelude.Text
    :> ( "listV2"
           :> ( QueryParam "currency" Kernel.Types.Common.Currency
                  :> ( QueryParam
                         "customerPhoneNo"
                         Kernel.Prelude.Text
                         :> ( QueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                :> ( QueryParam
                                       "driverPhoneNo"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "fleetOwnerId"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "from"
                                                     Kernel.Prelude.UTCTime
                                                     :> ( QueryParam
                                                            "fromAmount"
                                                            Kernel.Types.Common.HighPrecMoney
                                                            :> ( QueryParam
                                                                   "limit"
                                                                   Kernel.Prelude.Int
                                                                   :> ( QueryParam
                                                                          "offset"
                                                                          Kernel.Prelude.Int
                                                                          :> ( QueryParam
                                                                                 "paymentMode"
                                                                                 PaymentMode
                                                                                 :> ( QueryParam
                                                                                        "rideId"
                                                                                        (Kernel.Types.Id.Id Dashboard.Common.Ride)
                                                                                        :> ( QueryParam
                                                                                               "rideShortId"
                                                                                               (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                                                               :> ( QueryParam
                                                                                                      "rideStatus"
                                                                                                      RideStatus
                                                                                                      :> ( QueryParam
                                                                                                             "to"
                                                                                                             Kernel.Prelude.UTCTime
                                                                                                             :> ( QueryParam
                                                                                                                    "toAmount"
                                                                                                                    Kernel.Types.Common.HighPrecMoney
                                                                                                                    :> Get
                                                                                                                         '[JSON]
                                                                                                                         RideListResV2
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostRideEndMultiple = "end" :> (ReqBody '[JSON] MultipleRideEndReq :> Post '[JSON] MultipleRideEndResp)

type PostRideEndMultipleHelper = "end" :> (QueryParam "requestorId" Kernel.Prelude.Text :> (ReqBody '[JSON] MultipleRideEndReq :> Post '[JSON] MultipleRideEndResp))

type PostRideCancelMultiple = "cancel" :> (ReqBody '[JSON] MultipleRideCancelReq :> Post '[JSON] MultipleRideCancelResp)

type PostRideCancelMultipleHelper = "cancel" :> (QueryParam "requestorId" Kernel.Prelude.Text :> (ReqBody '[JSON] MultipleRideCancelReq :> Post '[JSON] MultipleRideCancelResp))

type GetRideInfo =
  Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride)
    :> ( "info"
           :> ( QueryParam "detailGroups" [RideDetailGroup]
                  :> ( QueryParam
                         "financeData"
                         Kernel.Prelude.Bool
                         :> Get '[JSON] RideInfoRes
                     )
              )
       )

type GetRideFinanceInfo = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("financeInfo" :> Get '[JSON] RideFinanceInfoRes)

type GetRideEvidence = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("evidence" :> Get '[JSON] RideEvidenceListRes)

type GetRideEvidenceFile = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("evidence" :> (Capture "evidenceId" Kernel.Prelude.Text :> ("file" :> Get '[JSON] RideEvidenceFileRes)))

type PostRideEvidenceVisibility =
  Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride)
    :> ( "evidence"
           :> ( Capture "evidenceId" Kernel.Prelude.Text
                  :> ( "visibility"
                         :> ( ReqBody
                                '[JSON]
                                SetRideEvidenceVisibilityReq
                                :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostRideEvidenceVisibilityHelper =
  Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride)
    :> ( "evidence"
           :> ( Capture
                  "evidenceId"
                  Kernel.Prelude.Text
                  :> ( "visibility"
                         :> ( QueryParam "requestorId" Kernel.Prelude.Text
                                :> ( ReqBody '[JSON] SetRideEvidenceVisibilityReq
                                       :> Post
                                            '[JSON]
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type PostRideSync = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("sync" :> Post '[JSON] RideSyncRes)

type PostRideSyncMultiple = "sync" :> (ReqBody '[JSON] MultipleRideSyncReq :> Post '[JSON] MultipleRideSyncRes)

type PostRideRoute = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("route" :> Post '[JSON] RideRouteRes)

type GetRideEstimatedRoute = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("estimatedRoute" :> Get '[JSON] RideEstimatedRouteRes)

type GetRideSnappedRoute = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("snappedRoute" :> Get '[JSON] RideSnappedRouteRes)

type GetRideKaptureList =
  "kapture"
    :> ( "list"
           :> ( QueryParam "rideShortId" (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                  :> ( QueryParam
                         "countryCode"
                         Kernel.Prelude.Text
                         :> ( QueryParam "phoneNumber" Kernel.Prelude.Text
                                :> ( QueryParam "supportPhoneNumber" Kernel.Prelude.Text
                                       :> Get
                                            '[JSON]
                                            TicketRideListRes
                                   )
                            )
                     )
              )
       )

type GetRideFareBreakUp = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("fareBreakUp" :> Get '[JSON] FareBreakUpRes)

type PostRideWaiverRideCancellationPenalty =
  Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride)
    :> ( "waiverRideCancellationPenalty"
           :> ( ReqBody
                  '[JSON]
                  WaiverRideCancellationPenaltyReq
                  :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
              )
       )

type GetRideNearby = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("nearby" :> Get '[JSON] NearbyResp)

type GetRideCallCount = Capture "rideId" (Kernel.Types.Id.Id Dashboard.Common.Ride) :> ("callCount" :> Get '[JSON] RideCallCountRes)

type GetRideFlowDebug =
  "flowDebug"
    :> ( QueryParam "bapBookingId" Kernel.Prelude.Text
           :> ( QueryParam "bapRideId" Kernel.Prelude.Text
                  :> ( QueryParam
                         "bapRideShortId"
                         Kernel.Prelude.Text
                         :> ( QueryParam "bapSearchRequestId" Kernel.Prelude.Text
                                :> ( QueryParam "bookingId" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "rideId"
                                              (Kernel.Types.Id.Id Dashboard.Common.Ride)
                                              :> ( QueryParam
                                                     "rideShortId"
                                                     (Kernel.Types.Id.ShortId Dashboard.Common.Ride)
                                                     :> ( QueryParam
                                                            "searchRequestId"
                                                            Kernel.Prelude.Text
                                                            :> Get
                                                                 '[JSON]
                                                                 RideFlowDebugRes
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

data RideAPIs = RideAPIs
  { getRideAgentList :: Kernel.Prelude.Maybe BookingStatus -> (Kernel.Prelude.Maybe Kernel.Types.Common.Currency -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient RideListRes))))))))),
    getRideList :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe BookingStatus -> (Kernel.Prelude.Maybe Kernel.Types.Common.Currency -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe [RideDetailGroup] -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe PaymentCollector -> (Kernel.Prelude.Maybe PaymentMode -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient RideListRes))))))))))))))))))))),
    getRideListV2 :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Types.Common.Currency -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe PaymentMode -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe RideStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> EulerHS.Types.EulerClient RideListResV2))))))))))))))),
    postRideEndMultiple :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (MultipleRideEndReq -> EulerHS.Types.EulerClient MultipleRideEndResp),
    postRideCancelMultiple :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (MultipleRideCancelReq -> EulerHS.Types.EulerClient MultipleRideCancelResp),
    getRideInfo :: Kernel.Types.Id.Id Dashboard.Common.Ride -> (Kernel.Prelude.Maybe [RideDetailGroup] -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient RideInfoRes)),
    getRideFinanceInfo :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideFinanceInfoRes,
    getRideEvidence :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideEvidenceListRes,
    getRideEvidenceFile :: Kernel.Types.Id.Id Dashboard.Common.Ride -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient RideEvidenceFileRes),
    postRideEvidenceVisibility :: Kernel.Types.Id.Id Dashboard.Common.Ride -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (SetRideEvidenceVisibilityReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    postRideSync :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideSyncRes,
    postRideSyncMultiple :: MultipleRideSyncReq -> EulerHS.Types.EulerClient MultipleRideSyncRes,
    postRideRoute :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideRouteRes,
    getRideEstimatedRoute :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideEstimatedRouteRes,
    getRideSnappedRoute :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideSnappedRouteRes,
    getRideKaptureList :: Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient TicketRideListRes))),
    getRideFareBreakUp :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient FareBreakUpRes,
    postRideWaiverRideCancellationPenalty :: Kernel.Types.Id.Id Dashboard.Common.Ride -> (WaiverRideCancellationPenaltyReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getRideNearby :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient NearbyResp,
    getRideCallCount :: Kernel.Types.Id.Id Dashboard.Common.Ride -> EulerHS.Types.EulerClient RideCallCountRes,
    getRideFlowDebug :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient RideFlowDebugRes)))))))
  }

mkRideAPIs :: Client EulerHS.Types.EulerClient API -> RideAPIs
mkRideAPIs rideClient = (RideAPIs {..})
  where
    getRideAgentList :<|> getRideList :<|> getRideListV2 :<|> postRideEndMultiple :<|> postRideCancelMultiple :<|> getRideInfo :<|> getRideFinanceInfo :<|> getRideEvidence :<|> getRideEvidenceFile :<|> postRideEvidenceVisibility :<|> postRideSync :<|> postRideSyncMultiple :<|> postRideRoute :<|> getRideEstimatedRoute :<|> getRideSnappedRoute :<|> getRideKaptureList :<|> getRideFareBreakUp :<|> postRideWaiverRideCancellationPenalty :<|> getRideNearby :<|> getRideCallCount :<|> getRideFlowDebug = rideClient

data RideUserActionType
  = GET_RIDE_AGENT_LIST
  | GET_RIDE_LIST
  | GET_RIDE_LIST_V2
  | POST_RIDE_END_MULTIPLE
  | POST_RIDE_CANCEL_MULTIPLE
  | GET_RIDE_INFO
  | GET_RIDE_FINANCE_INFO
  | GET_RIDE_EVIDENCE
  | GET_RIDE_EVIDENCE_FILE
  | POST_RIDE_EVIDENCE_VISIBILITY
  | POST_RIDE_SYNC
  | POST_RIDE_SYNC_MULTIPLE
  | POST_RIDE_ROUTE
  | GET_RIDE_ESTIMATED_ROUTE
  | GET_RIDE_SNAPPED_ROUTE
  | GET_RIDE_KAPTURE_LIST
  | GET_RIDE_FARE_BREAK_UP
  | POST_RIDE_WAIVER_RIDE_CANCELLATION_PENALTY
  | GET_RIDE_NEARBY
  | GET_RIDE_CALL_COUNT
  | GET_RIDE_FLOW_DEBUG
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''RideUserActionType])
