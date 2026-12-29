{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.ScheduledBooking where

import qualified Dashboard.Common
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types
import qualified Domain.Types.RideStatus
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant

data AssignDriverReq = AssignDriverReq {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, clientId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AssignDriverReq where
  hideSecrets = Kernel.Prelude.identity

data AssignmentStatus
  = ASSIGNED
  | UNASSIGNED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data BookingStatus
  = NEW
  | TRIP_ASSIGNED
  | COMPLETED
  | CANCELLED
  | REALLOCATED
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CancellationSource
  = ByUser
  | ByDriver
  | ByMerchant
  | ByAllocator
  | ByApplication
  | ByFleetOwner
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data DriverDistanceRes = DriverDistanceRes
  { assigned :: Kernel.Prelude.Bool,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverCurrentLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    distanceToPickupMeters :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    etaToPickupSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    computedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LocationAPIEntity = LocationAPIEntity
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    street :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    country :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    building :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    door :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    areaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fullAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NearbyDriverItem = NearbyDriverItem
  { driverId :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceTiers :: [Dashboard.Common.ServiceTierType],
    straightLineDistanceMeters :: Kernel.Types.Common.Meters,
    rating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    totalRides :: Kernel.Prelude.Int,
    cancellationRatePercent :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    isFavourite :: Kernel.Prelude.Bool,
    fitsGroup :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NearbyDriverSortBy
  = DISTANCE
  | RATING
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data NearbyDriversRes = NearbyDriversRes {radiusKm :: Kernel.Prelude.Double, searchedAt :: Kernel.Prelude.UTCTime, totalCount :: Kernel.Prelude.Int, drivers :: [NearbyDriverItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OpsNote = OpsNote
  { id :: Kernel.Prelude.Text,
    authorId :: Kernel.Prelude.Text,
    authorName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    content :: Domain.Types.TranslationKey.TranslatedText,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OpsNoteReq = OpsNoteReq {content :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets OpsNoteReq where
  hideSecrets = Kernel.Prelude.identity

data ReallocationEventItem = ReallocationEventItem
  { bookingId :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideStatus :: Kernel.Prelude.Maybe Domain.Types.RideStatus.RideStatus,
    bookingStatus :: BookingStatus,
    becameCurrentAt :: Kernel.Prelude.UTCTime,
    cancelledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cancellationSource :: Kernel.Prelude.Maybe CancellationSource,
    cancellationReasonCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationAdditionalInfo :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    driverDistToPickupAtCancel :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingCityCount = ScheduledBookingCityCount {city :: Kernel.Types.Beckn.Context.City, cityName :: Kernel.Prelude.Text, unassigned :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingCityWiseCountRes = ScheduledBookingCityWiseCountRes {cities :: [ScheduledBookingCityCount]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingGateSummary = ScheduledBookingGateSummary {pickupArea :: Kernel.Prelude.Text, total :: Kernel.Prelude.Int, assigned :: Kernel.Prelude.Int, unassigned :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingInfoRes = ScheduledBookingInfoRes
  { transactionId :: Kernel.Prelude.Text,
    bookingId :: Kernel.Prelude.Text,
    tripCategory :: Domain.Types.TripCategory,
    scheduledAt :: Kernel.Prelude.UTCTime,
    roundTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    returnTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    fromLocation :: LocationAPIEntity,
    stops :: [LocationAPIEntity],
    toLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bookingStatus :: BookingStatus,
    rideStatus :: Kernel.Prelude.Maybe Domain.Types.RideStatus.RideStatus,
    driverCurrentLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    driverDistanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    driverEtaToPickupSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    estimatedDurationSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Text,
    reallocationHistory :: [ReallocationEventItem],
    opsNotes :: [OpsNote],
    minWalletBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    numberOfPassengers :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCheckInBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCabinBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    luggageCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingListItem = ScheduledBookingListItem
  { transactionId :: Kernel.Prelude.Text,
    bookingId :: Kernel.Prelude.Text,
    tripCategory :: Domain.Types.TripCategory,
    scheduledAt :: Kernel.Prelude.UTCTime,
    fromLocation :: LocationAPIEntity,
    toLocation :: Kernel.Prelude.Maybe LocationAPIEntity,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bookingStatus :: BookingStatus,
    rideStatus :: Kernel.Prelude.Maybe Domain.Types.RideStatus.RideStatus,
    reallocationCount :: Kernel.Prelude.Int,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Text,
    cancellationSource :: Kernel.Prelude.Maybe CancellationSource,
    cancellationReasonCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationAdditionalInfo :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    pickupArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    numberOfPassengers :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCheckInBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCabinBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingListRes = ScheduledBookingListRes {totalItems :: Kernel.Prelude.Int, bookings :: [ScheduledBookingListItem], specialLocationSummary :: Kernel.Prelude.Maybe ScheduledBookingSpecialLocationSummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScheduledBookingSpecialLocationSummary = ScheduledBookingSpecialLocationSummary {total :: Kernel.Prelude.Int, assigned :: Kernel.Prelude.Int, unassigned :: Kernel.Prelude.Int, gates :: [ScheduledBookingGateSummary]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetScheduledBookingList =
  "list" :> QueryParam "assignmentStatus" AssignmentStatus :> QueryParam "customerPhoneNo" Kernel.Prelude.Text
    :> QueryParam
         "driverCountryCode"
         Kernel.Prelude.Text
    :> QueryParam "driverPhoneNo" Kernel.Prelude.Text
    :> QueryParam "dropCategory" Kernel.Prelude.Text
    :> QueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "isHistory"
         Kernel.Prelude.Bool
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "pickupArea"
         Kernel.Prelude.Text
    :> QueryParam
         "to"
         Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         ScheduledBookingListRes

type GetScheduledBookingCityWiseCount = "cityWiseCount" :> QueryParam "from" Kernel.Prelude.UTCTime :> QueryParam "to" Kernel.Prelude.UTCTime :> Get '[JSON] ScheduledBookingCityWiseCountRes

type GetScheduledBookingInfo = Capture "transactionId" Kernel.Prelude.Text :> "info" :> Get '[JSON] ScheduledBookingInfoRes

type GetScheduledBookingDriverDistance = Capture "transactionId" Kernel.Prelude.Text :> "driverDistance" :> Get '[JSON] DriverDistanceRes

type GetScheduledBookingNearbyDrivers =
  Capture "transactionId" Kernel.Prelude.Text :> "nearbyDrivers" :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "maxCancellationRatePercent"
         Kernel.Prelude.Int
    :> QueryParam "minCompletedRides" Kernel.Prelude.Int
    :> QueryParam
         "minRating"
         Kernel.Prelude.Double
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "onlyFavourites"
         Kernel.Prelude.Bool
    :> QueryParam
         "radiusKm"
         Kernel.Prelude.Double
    :> QueryParam
         "sortBy"
         NearbyDriverSortBy
    :> QueryParam
         "tags"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         NearbyDriversRes

type PostScheduledBookingAssign = Capture "transactionId" Kernel.Prelude.Text :> "assign" :> ReqBody '[JSON] AssignDriverReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostScheduledBookingUnassign = Capture "transactionId" Kernel.Prelude.Text :> "unassign" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostScheduledBookingOpsNote = Capture "transactionId" Kernel.Prelude.Text :> "opsNote" :> ReqBody '[JSON] OpsNoteReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data ScheduledBookingUserActionType
  = GET_SCHEDULED_BOOKING_LIST
  | GET_SCHEDULED_BOOKING_CITY_WISE_COUNT
  | GET_SCHEDULED_BOOKING_INFO
  | GET_SCHEDULED_BOOKING_DRIVER_DISTANCE
  | GET_SCHEDULED_BOOKING_NEARBY_DRIVERS
  | POST_SCHEDULED_BOOKING_ASSIGN
  | POST_SCHEDULED_BOOKING_UNASSIGN
  | POST_SCHEDULED_BOOKING_OPS_NOTE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''AssignmentStatus)

$(mkHttpInstancesForEnum ''NearbyDriverSortBy)

$(Data.Singletons.TH.genSingletons [''ScheduledBookingUserActionType])
