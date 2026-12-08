{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.RideRunOverview where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.RiderConfig
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data RideRunOverviewRes = RideRunOverviewRes {stops :: [RideRunStop]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunPassengerCallRes = RideRunPassengerCallRes {callId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, mode :: Domain.Types.RiderConfig.SharedCabCallMode, phone :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunStop = RideRunStop
  { address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    passengers :: [RideRunStopPassenger],
    placeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reached :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunStopAction
  = PICKUP
  | DROP
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunStopPassenger = RideRunStopPassenger
  { action :: RideRunStopAction,
    bookingId :: Kernel.Prelude.Text,
    doneAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    isYou :: Kernel.Prelude.Bool,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: RideRunStopStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RideRunStopStatus
  = PENDING
  | DONE
  | CANCELLED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
