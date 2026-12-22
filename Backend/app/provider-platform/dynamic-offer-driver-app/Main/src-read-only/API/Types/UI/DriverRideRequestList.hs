{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverRideRequestList where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Common
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.ParcelType
import qualified Domain.Types.SearchRequest
import qualified Domain.Types.SearchRequestForDriver
import qualified Domain.Types.SearchTry
import qualified Domain.Types.Trip
import qualified Domain.Types.VehicleCategory
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

newtype DriverRideRequestListResp = DriverRideRequestListResp {requests :: [RideRequestEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRequestEntity = RideRequestEntity
  { id :: Kernel.Types.Id.Id Domain.Types.SearchRequestForDriver.SearchRequestForDriver,
    searchRequestId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.SearchRequest.SearchRequest),
    searchTryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.SearchTry.SearchTry),
    status :: RideRequestStatus,
    notShown :: Kernel.Prelude.Bool,
    sentAt :: Kernel.Prelude.UTCTime,
    shownAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    respondedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    validTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    tripDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    distanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    durationToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    distanceUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit,
    baseFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverMinExtraFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverMaxExtraFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverStepFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverDefaultStepFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    commissionCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Maybe Kernel.Types.Common.Currency,
    vehicleServiceTier :: Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    airConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    parcelType :: Kernel.Prelude.Maybe Domain.Types.ParcelType.ParcelType,
    parcelQuantity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    middleStopCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    isFavourite :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSafetyPlus :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isForwardRequest :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isAutoAccepted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tripCategory :: Kernel.Prelude.Maybe Domain.Types.Trip.TripCategory,
    roundTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    returnTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    isScheduled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    numberOfLuggages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCheckInBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCabinBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    paymentMode :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentMode,
    specialLocationTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    specialLocationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropArea :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickup :: Kernel.Prelude.Maybe RideRequestLocation,
    drop :: Kernel.Prelude.Maybe RideRequestLocation
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRequestLocation = RideRequestLocation
  { lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    door :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    building :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    street :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    areaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRequestStatus
  = ACCEPTED
  | REJECTED
  | WITHDRAWN
  | PENDING
  | EXPIRED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
