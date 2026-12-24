{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.Sos where

import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Domain.Types.Ride
import qualified Domain.Types.VehicleVariant
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Safety.Domain.Types.Sos
import Servant
import Tools.Auth

data MarkAsSafeReq = MarkAsSafeReq {contacts :: Kernel.Prelude.Maybe [Data.Text.Text], isEndLiveTracking :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, isRideEnded :: Kernel.Prelude.Maybe Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideDetailsForDriverRes = RideDetailsForDriverRes
  { driverName :: Data.Text.Text,
    dropLocation :: Kernel.Prelude.Maybe SosRideLocation,
    pickupLocation :: Kernel.Prelude.Maybe SosRideLocation,
    rideStatus :: Kernel.Prelude.Maybe Domain.Types.Ride.RideStatus,
    trackingUrl :: Data.Text.Text,
    tripEndPos :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    tripStartPos :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    vehicleColor :: Kernel.Prelude.Maybe Data.Text.Text,
    vehicleModel :: Kernel.Prelude.Maybe Data.Text.Text,
    vehicleNumber :: Data.Text.Text,
    vehicleVariant :: Kernel.Prelude.Maybe Domain.Types.VehicleVariant.VehicleVariant
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SosDetailsRes = SosDetailsRes {sos :: Kernel.Prelude.Maybe Safety.Domain.Types.Sos.Sos}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SosReq = SosReq
  { customerLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    flow :: Safety.Domain.Types.Sos.SosType,
    isRideEnded :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    notifyAllContacts :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    rideId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Ride.Ride),
    sendPNOnPostRideSOS :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SosRes = SosRes {sosId :: Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SosRideLocation = SosRideLocation {address :: Kernel.Prelude.Maybe Data.Text.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
