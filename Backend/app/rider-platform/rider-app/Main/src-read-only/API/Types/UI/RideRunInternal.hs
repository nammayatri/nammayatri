{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.RideRunInternal where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.BookingStatus
import qualified Domain.Types.RideStatus
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data AttachRunPassenger = AttachRunPassenger {drop :: RideRunPoint, personId :: Kernel.Prelude.Text, pickup :: RideRunPoint}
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

data RideRunPassenger = RideRunPassenger
  { bookingId :: Kernel.Prelude.Text,
    bookingStatus :: Domain.Types.BookingStatus.BookingStatus,
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLon :: Kernel.Prelude.Double,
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

data RideRunPoint = RideRunPoint {address :: Kernel.Prelude.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
