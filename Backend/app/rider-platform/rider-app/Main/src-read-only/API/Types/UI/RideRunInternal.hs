{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.RideRunInternal where

import Data.OpenApi (ToSchema)
import qualified Data.Time.Calendar
import qualified Domain.Types.BookingStatus
import qualified Domain.Types.RideStatus
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data AttachRunPassenger = AttachRunPassenger {drop :: RideRunPoint, personId :: Kernel.Prelude.Text, pickup :: RideRunPoint, pickupTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttachRunPassengersReq = AttachRunPassengersReq {passengers :: [AttachRunPassenger]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttachRunPassengersRes = AttachRunPassengersRes {bookingIds :: [Kernel.Prelude.Text], bppRideId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ConfirmRunPickupReq = ConfirmRunPickupReq {boardedBookingIds :: [Kernel.Prelude.Text], noShowBookingIds :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CorporateRunAssignedReq = CorporateRunAssignedReq
  { awaitingActivation :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    bppBookingId :: Kernel.Prelude.Text,
    bppRideId :: Kernel.Prelude.Text,
    bppSubscriberId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverMobileNumber :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    runDrop :: RideRunPoint,
    runPickup :: RideRunPoint,
    serviceDate :: Data.Time.Calendar.Day,
    startTime :: Kernel.Prelude.UTCTime,
    trackingUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Text,
    vehicleColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleServiceTierType :: Kernel.Prelude.Text,
    vehicleVariant :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CorporateRunEvent
  = ACTIVATED
  | STARTED
  | DRIVER_ARRIVED
  | STOP_ARRIVED
  | STOP_DEPARTED
  | COMPLETED
  | CANCELLED
  | DRIVER_DROPPED
  | NEW_MESSAGE
  | SAFETY_ALERT
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CorporateRunEventReq = CorporateRunEventReq
  { bppBookingId :: Kernel.Prelude.Text,
    bppRideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelledBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    event :: CorporateRunEvent,
    message :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunPassenger = RideRunPassenger
  { bookingId :: Kernel.Prelude.Text,
    bookingStatus :: Domain.Types.BookingStatus.BookingStatus,
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLon :: Kernel.Prelude.Double,
    maskedMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Text,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Double,
    rideId :: Kernel.Prelude.Text,
    rideStatus :: Domain.Types.RideStatus.RideStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunPassengerPhone = RideRunPassengerPhone {mobileCountryCode :: Kernel.Prelude.Text, mobileNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunPoint = RideRunPoint {address :: Kernel.Prelude.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
