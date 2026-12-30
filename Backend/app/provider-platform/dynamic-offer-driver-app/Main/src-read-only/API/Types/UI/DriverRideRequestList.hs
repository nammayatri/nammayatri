{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverRideRequestList where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Common
import qualified Domain.Types.SearchRequestForDriver
import qualified Domain.Types.Trip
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
    status :: RideRequestStatus,
    notShown :: Kernel.Prelude.Bool,
    sentAt :: Kernel.Prelude.UTCTime,
    tripDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    tripDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    distanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    baseFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Maybe Kernel.Types.Common.Currency,
    vehicleServiceTier :: Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    middleStopCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tripCategory :: Kernel.Prelude.Maybe Domain.Types.Trip.TripCategory,
    roundTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    returnTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    isScheduled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    specialLocationTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickup :: Kernel.Prelude.Maybe RideRequestLocation,
    drop :: Kernel.Prelude.Maybe RideRequestLocation
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRequestLocation = RideRequestLocation {address :: Kernel.Prelude.Maybe Kernel.Prelude.Text, area :: Kernel.Prelude.Maybe Kernel.Prelude.Text, city :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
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
